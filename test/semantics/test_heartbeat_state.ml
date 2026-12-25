open Core
open Async
open Vcaml
module State = Private.Heartbeat_state
module Call = State.Call
module Sleep = State.Sleep

(* Neovim's stack and the two pipes, driven by random steps. [State] only sees the
   messages; the model looks at the stack. *)

module Step = struct
  type t =
    | Timer_calls
    | Neovim_reads
    | Neovim_wakes
    | Plugin_reads
    | Handler_calls (* asks Neovim to run a function that calls the plugin *)
    | Plugin_heartbeats
    | Plugin_responds
  [@@deriving quickcheck, sexp_of]
end

module Model = struct
  type frame =
    | Call_frame of int
    | Sleep_frame of Sleep.t

  type to_neovim =
    | Run_call
    | Run_sleep of Sleep.t
    | Response of int

  type to_plugin =
    | Call of
        { id : int
        ; below : Sleep.t list
        }
    | Started of Sleep.t
    | Completed of Sleep.t

  type t =
    { stack : frame list
    ; to_neovim : to_neovim Fqueue.t
    ; to_plugin : to_plugin Fqueue.t
    ; next_call : int
    ; open_calls : (int * Call.t * Sleep.t list) list (* received; innermost first *)
    ; sleeps : Sleep.t list (* sent, completion not received *)
    ; state : State.t
    }

  let init =
    { stack = []
    ; to_neovim = Fqueue.empty
    ; to_plugin = Fqueue.empty
    ; next_call = 0
    ; open_calls = []
    ; sleeps = []
    ; state = State.empty
    }
  ;;

  let mem sleeps sleep = List.mem sleeps sleep ~equal:[%compare.equal: Sleep.t]

  let neovim_calls t =
    let below =
      List.filter_map t.stack ~f:(function
        | Sleep_frame sleep -> Some sleep
        | Call_frame _ -> None)
    in
    { t with
      stack = Call_frame t.next_call :: t.stack
    ; to_plugin = Fqueue.enqueue t.to_plugin (Call { id = t.next_call; below })
    ; next_call = t.next_call + 1
    }
  ;;

  let must_await t ~below = List.exists t.sleeps ~f:(fun sleep -> not (mem below sleep))

  let neovim_reads t =
    match Fqueue.dequeue t.to_neovim with
    | None -> t
    | Some (message, to_neovim) ->
      let t = { t with to_neovim } in
      (match message with
       | Run_call -> neovim_calls t
       | Run_sleep sleep ->
         { t with
           stack = Sleep_frame sleep :: t.stack
         ; to_plugin = Fqueue.enqueue t.to_plugin (Started sleep)
         }
       | Response id ->
         (match t.stack with
          | Call_frame id' :: stack when id = id' -> { t with stack }
          | _ -> raise_s [%message "Out-of-order response" (id : int)]))
  ;;

  let plugin_reads t =
    match Fqueue.dequeue t.to_plugin with
    | None -> t
    | Some (message, to_plugin) ->
      let t = { t with to_plugin } in
      (match message with
       | Started sleep -> { t with state = State.sleep_started t.state sleep }
       | Completed sleep ->
         { t with
           state = State.sleep_completed t.state sleep
         ; sleeps =
             List.filter t.sleeps ~f:(fun s -> not ([%compare.equal: Sleep.t] s sleep))
         }
       | Call { id; below } ->
         let state, call = State.call_received t.state in
         let state = State.start_heartbeats state call in
         { t with state; open_calls = (id, call, below) :: t.open_calls })
  ;;

  (* The client flushes before it responds, so no call is on its way. *)
  let flushed t =
    (not
       (Fqueue.exists t.to_neovim ~f:(function
          | Run_call -> true
          | Run_sleep _ | Response _ -> false)))
    && not
         (Fqueue.exists t.to_plugin ~f:(function
            | Call _ -> true
            | Started _ | Completed _ -> false))
  ;;

  let step t (step : Step.t) =
    match step, t.stack, t.open_calls with
    | Timer_calls, ([] | Sleep_frame _ :: _), _ -> neovim_calls t
    | Neovim_wakes, Sleep_frame sleep :: stack, _ ->
      { t with stack; to_plugin = Fqueue.enqueue t.to_plugin (Completed sleep) }
    | Neovim_reads, _, _ -> neovim_reads t
    | Plugin_reads, _, _ -> plugin_reads t
    | Handler_calls, _, _ :: _ ->
      { t with to_neovim = Fqueue.enqueue t.to_neovim Run_call }
    | Plugin_heartbeats, _, (_, call, _) :: _ ->
      (match State.next_heartbeat t.state call with
       | `Later | `Never -> t
       | `Now ->
         let state, sleep = State.sleep_sent t.state in
         { t with
           state
         ; sleeps = sleep :: t.sleeps
         ; to_neovim = Fqueue.enqueue t.to_neovim (Run_sleep sleep)
         })
    | Plugin_responds, _, (id, call, _) :: open_calls
      when flushed t && not (State.must_await_sleep t.state call) ->
      { t with
        state = State.call_returned t.state call
      ; open_calls
      ; to_neovim = Fqueue.enqueue t.to_neovim (Response id)
      }
    | ( (Timer_calls | Neovim_wakes | Handler_calls | Plugin_heartbeats | Plugin_responds)
      , _
      , _ ) -> t
  ;;

  let check t =
    List.iter t.open_calls ~f:(fun (id, call, below) ->
      [%test_result: bool]
        ~message:[%string "call %{id#Int}"]
        (State.must_await_sleep t.state call)
        ~expect:(must_await t ~below))
  ;;
end

let%test_unit
    "∀ steps. a call awaits a sleep ⇔ it is not below the call on Neovim's stack"
  =
  Quickcheck.test
    ~trials:10_000
    ~sexp_of:[%sexp_of: Step.t list]
    ~shrinker:[%quickcheck.shrinker: Step.t list]
    (List.gen_with_length 100 [%quickcheck.generator: Step.t])
    ~f:(fun steps ->
      let (_ : Model.t) =
        List.fold steps ~init:Model.init ~f:(fun t step ->
          let t = Model.step t step in
          Model.check t;
          t)
      in
      ())
;;

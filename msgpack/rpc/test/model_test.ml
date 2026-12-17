open Core
open Async

(* The test plays the peer of a connected [Msgpack_rpc.t] and, after every step, compares
   what it observes of the RPC with a model: how each call resolved, what reached
   [on_error], what the notification handlers saw and how the RPC answered the peer's
   requests. *)

let echo = "echo" (* request handler: [Ok (Array params)] *)
let fail = "fail" (* request handler: an error *)
let note = "note" (* notification handler *)
let barrier = "barrier" (* notification handler the test waits on *)

module Target = struct
  (* Where a response goes: the k-th pending call or the k-th answered one (k mod their
     number; nothing is sent if there are none), or any uint32 msgid. *)
  type t =
    | Pending of int
    | Answered of int
    | Msgid of int
  [@@deriving sexp_of]
end

module Peer_message = struct
  type t =
    | Response of
        { target : Target.t
        ; result : (Msgpack.t, Msgpack.t) Result.t
        }
    | Notification of
        { method_name : string
        ; params : Msgpack.t list
        }
    | Request of
        { method_name : string
        ; params : Msgpack.t list
        }
  [@@deriving sexp_of]
end

module Action = struct
  type t =
    | Call of Msgpack.t list (* the client calls; the peer reads the request *)
    | Peer of Peer_message.t list (* the peer sends these in one write *)
  [@@deriving sexp_of]
end

module Call_state = struct
  type t =
    | Pending
    | Answered of (Msgpack.t, Msgpack.t) Result.t
    | Failed (* the connection closed first *)
  [@@deriving sexp_of]
end

module Notification = struct
  type t =
    | Handled of Msgpack.t list (* by [note]'s handler *)
    | Default of string * Msgpack.t list
  [@@deriving sexp_of]
end

module Observation = struct
  type t =
    { calls : (int * Call_state.t) list (* by msgid, in call order *)
    ; errors : Msgpack_rpc.Error.t list (* passed to [on_error] *)
    ; notifications : Notification.t list
    ; responses : (int * (Msgpack.t, unit) Result.t) list
      (* to the peer's requests, by msgid; [Error ()] is any error *)
    }
  [@@deriving sexp_of]
end

module Model = struct
  type t = Observation.t

  let empty : t = { calls = []; errors = []; notifications = []; responses = [] }

  let msgid (t : t) (target : Target.t) =
    let nth msgids k =
      match msgids with
      | [] -> None
      | _ -> Some (List.nth_exn msgids (k % List.length msgids))
    in
    let in_state f =
      List.filter_map t.calls ~f:(fun (msgid, state) -> Option.some_if (f state) msgid)
    in
    match target with
    | Pending k ->
      nth
        (in_state (function
           | Pending -> true
           | Answered _ | Failed -> false))
        k
    | Answered k ->
      nth
        (in_state (function
           | Answered _ -> true
           | Pending | Failed -> false))
        k
    | Msgid msgid -> Some msgid
  ;;

  let call (t : t) msgid = { t with calls = t.calls @ [ msgid, Pending ] }

  (* A response settles its call if that is pending, else it goes to [on_error]. *)
  let respond (t : t) ~msgid ~result ~message =
    match List.Assoc.find t.calls msgid ~equal:Int.equal with
    | Some Pending ->
      { t with
        calls =
          List.map t.calls ~f:(fun (id, state) ->
            id, if id = msgid then Call_state.Answered result else state)
      }
    | Some (Answered _ | Failed) | None ->
      { t with errors = t.errors @ [ Response_for_unknown_request message ] }
  ;;

  let notify (t : t) ~method_name ~params =
    let notification : Notification.t =
      if String.equal method_name note
      then Handled params
      else Default (method_name, params)
    in
    { t with notifications = t.notifications @ [ notification ] }
  ;;

  let request (t : t) ~msgid ~method_name ~params =
    let response =
      if String.equal method_name echo then Ok (Msgpack.Array params) else Error ()
    in
    { t with responses = t.responses @ [ msgid, response ] }
  ;;

  let close (t : t) =
    { t with
      calls =
        List.map t.calls ~f:(fun (msgid, state) ->
          ( msgid
          , match state with
            | Pending -> Call_state.Failed
            | (Answered _ | Failed) as state -> state ))
    }
  ;;
end

(* The real thing: an RPC connected over pipes to the test, which plays the peer. *)
module Harness = struct
  type t =
    { rpc : Msgpack_rpc.t
    ; raised : exn Ivar.t (* what escaped [Msgpack_rpc]'s event loop *)
    ; calls : (int * (Msgpack.t, Msgpack.t) Result.t Or_error.t Deferred.t) Queue.t
    ; errors : Msgpack_rpc.Error.t Queue.t
    ; notifications : Notification.t Queue.t
    ; mutable barrier : unit Ivar.t
    ; peer_reader : Reader.t
    ; peer_writer : Writer.t
    ; peer_done : (unit, string) Result.t Deferred.t (* the peer read EOF *)
    ; requests : Msgpack.t Pipe.Reader.t (* from the client *)
    ; responses : Msgpack.t Pipe.Reader.t (* from the client *)
    ; received : (int * (Msgpack.t, unit) Result.t) Queue.t
    }

  let create () =
    let%bind `Reader c2p_r, `Writer c2p_w = Unix.pipe (Info.of_string "client → peer") in
    let%map `Reader p2c_r, `Writer p2c_w = Unix.pipe (Info.of_string "peer → client") in
    let errors = Queue.create () in
    let rpc = Msgpack_rpc.create ~on_error:(Queue.enqueue errors) in
    let peer_reader = Reader.create c2p_r in
    let requests, requests_w = Pipe.create () in
    let responses, responses_w = Pipe.create () in
    let peer_done =
      let%map result =
        Angstrom_async.parse_many
          Msgpack.Internal.Parser.msg
          (fun message ->
             (match message with
              | Array (Int 0 :: _) -> Pipe.write_without_pushback requests_w message
              | _ -> Pipe.write_without_pushback responses_w message);
             return ())
          peer_reader
      in
      Pipe.close requests_w;
      Pipe.close responses_w;
      result
    in
    let t =
      { rpc
      ; raised = Ivar.create ()
      ; calls = Queue.create ()
      ; errors
      ; notifications = Queue.create ()
      ; barrier = Ivar.create ()
      ; peer_reader
      ; peer_writer = Writer.create p2c_w
      ; peer_done
      ; requests
      ; responses
      ; received = Queue.create ()
      }
    in
    let register_request name response =
      ignore
        (Msgpack_rpc.register_request_handler
           rpc
           ~name
           ~f:(fun params -> return (response params, ()))
           ~on_response_sent:ignore
         : [ `Ok | `Duplicate ])
    in
    let register_notification name f =
      ignore
        (Msgpack_rpc.register_notification_handler rpc ~name ~f : [ `Ok | `Duplicate ])
    in
    register_request echo (fun params -> Ok (Msgpack.Array params));
    register_request fail (fun _ -> Or_error.error_string fail);
    register_notification note (fun params ->
      Queue.enqueue t.notifications (Handled params));
    register_notification barrier (fun _ -> Ivar.fill_if_empty t.barrier ());
    Msgpack_rpc.set_default_notification_handler rpc ~f:(fun ~name params ->
      Queue.enqueue t.notifications (Default (name, params)));
    let monitor = Monitor.create ~name:"Msgpack_rpc" () in
    Monitor.detach_and_iter_errors monitor ~f:(fun exn ->
      Ivar.fill_if_empty t.raised (Monitor.extract_exn exn));
    Scheduler.within ~monitor (fun () ->
      Msgpack_rpc.connect rpc (Reader.create p2c_r) (Writer.create c2p_w));
    t
  ;;

  (* Never waits on a dead event loop: fails as soon as it raises. *)
  let await t what deferred =
    match%map
      choose
        [ choice deferred (fun x -> `Determined x)
        ; choice (Ivar.read t.raised) (fun exn -> `Raised exn)
        ; choice (Clock.after (sec 10.)) (fun () -> `Timed_out)
        ]
    with
    | `Determined x -> x
    | `Raised exn -> raise_s [%message "Msgpack_rpc raised" (exn : exn)]
    | `Timed_out -> raise_s [%message "Timed out waiting for" ~_:(what : string)]
  ;;

  let call t parameters =
    let result = Msgpack_rpc.call t.rpc ~method_name:"m" ~parameters in
    match%map await t "the request" (Pipe.read t.requests) with
    | `Ok (Array [ Int 0; Int msgid; String "m"; Array params ])
      when List.equal Msgpack.equal params parameters ->
      Queue.enqueue t.calls (msgid, result);
      msgid
    | `Ok request ->
      raise_s
        [%message
          "Unexpected request" (request : Msgpack.t) (parameters : Msgpack.t list)]
    | `Eof -> raise_s [%message "The client closed the connection"]
  ;;

  let receive t message =
    match (message : Msgpack.t) with
    | Array [ Int 1; Int msgid; Nil; result ] ->
      Queue.enqueue t.received (msgid, Ok result)
    | Array [ Int 1; Int msgid; _; Nil ] -> Queue.enqueue t.received (msgid, Error ())
    | _ -> raise_s [%message "Not a response" (message : Msgpack.t)]
  ;;

  (* Sends [messages] in one write, then waits until the RPC has handled them: it handles
     messages in order, so the barrier comes after them. *)
  let send t messages ~requests =
    t.barrier <- Ivar.create ();
    Writer.write
      t.peer_writer
      (String.concat
         (List.map
            (messages @ [ Msgpack.Array [ Int 2; String barrier; Array [] ] ])
            ~f:Msgpack.string_of_t_exn));
    let%bind () = await t "the barrier" (Ivar.read t.barrier) in
    let%bind () =
      match requests with
      | 0 -> return ()
      | num_values ->
        (match%map await t "responses" (Pipe.read_exactly t.responses ~num_values) with
         | `Exactly responses -> Queue.iter responses ~f:(receive t)
         | `Fewer _ | `Eof -> raise_s [%message "The client closed the connection"])
    in
    (* Lets settled calls resolve. *)
    Scheduler.yield_until_no_jobs_remain ()
  ;;

  (* The peer hangs up; the client fails its pending calls and hangs up too. *)
  let close t =
    let%bind () = Writer.close t.peer_writer in
    let%bind parse_result = await t "the client to hang up" t.peer_done in
    let%bind () =
      await
        t
        "the calls to resolve"
        (Deferred.all_unit
           (List.map (Queue.to_list t.calls) ~f:(fun (_, result) ->
              Deferred.ignore_m result)))
    in
    Result.iter_error parse_result ~f:(fun error ->
      raise_s [%message "The client sent garbage" (error : string)]);
    let%bind responses = Pipe.to_list t.responses in
    List.iter responses ~f:(receive t);
    match%map Pipe.to_list t.requests with
    | [] -> ()
    | requests -> raise_s [%message "Unexpected requests" (requests : Msgpack.t list)]
  ;;

  let close_all t =
    Deferred.all_unit
      [ Writer.close t.peer_writer ~force_close:Deferred.unit
      ; Reader.close t.peer_reader
      ; Writer.close (Msgpack_rpc.writer t.rpc) ~force_close:Deferred.unit
      ; Reader.close (Msgpack_rpc.reader t.rpc)
      ]
  ;;

  let observe t : Observation.t =
    { calls =
        Queue.to_list t.calls
        |> List.map ~f:(fun (msgid, result) ->
          ( msgid
          , match Deferred.peek result with
            | None -> Call_state.Pending
            | Some (Ok response) -> Answered response
            | Some (Error _) -> Failed ))
    ; errors = Queue.to_list t.errors
    ; notifications = Queue.to_list t.notifications
    ; responses =
        Queue.to_list t.received
        |> List.stable_sort ~compare:(Comparable.lift Int.compare ~f:fst)
    }
  ;;
end

(* What the peer sends for [messages], and the model after them. Each message's target
   resolves against the model as the messages before it left it. *)
let encode (model : Model.t) ~request_id messages =
  let model, request_id, sent =
    List.fold
      messages
      ~init:(model, request_id, [])
      ~f:(fun (model, request_id, sent) (message : Peer_message.t) ->
        match message with
        | Response { target; result } ->
          (match Model.msgid model target with
           | None -> model, request_id, sent
           | Some msgid ->
             let message : Msgpack.t =
               match result with
               | Ok result -> Array [ Int 1; Int msgid; Nil; result ]
               | Error error -> Array [ Int 1; Int msgid; error; Nil ]
             in
             Model.respond model ~msgid ~result ~message, request_id, message :: sent)
        | Notification { method_name; params } ->
          ( Model.notify model ~method_name ~params
          , request_id
          , Array [ Int 2; String method_name; Array params ] :: sent )
        | Request { method_name; params } ->
          ( Model.request model ~msgid:request_id ~method_name ~params
          , request_id + 1
          , Array [ Int 0; Int request_id; String method_name; Array params ] :: sent ))
  in
  model, request_id, List.rev sent
;;

let run actions =
  let%bind harness = Harness.create () in
  Monitor.protect
    ~finally:(fun () -> Harness.close_all harness)
    (fun () ->
       let check model =
         [%test_result: Sexp.t]
           ([%sexp_of: Observation.t] (Harness.observe harness))
           ~expect:([%sexp_of: Observation.t] model)
       in
       let%bind model, (_ : int) =
         Deferred.List.fold
           actions
           ~init:(Model.empty, 0)
           ~f:(fun (model, request_id) (action : Action.t) ->
             let%map model, request_id =
               match action with
               | Call params ->
                 let%map msgid = Harness.call harness params in
                 if List.Assoc.mem model.calls msgid ~equal:Int.equal
                 then raise_s [%message "Reused msgid" (msgid : int)];
                 Model.call model msgid, request_id
               | Peer messages ->
                 let model, next_request_id, sent = encode model ~request_id messages in
                 let%map () =
                   Harness.send harness sent ~requests:(next_request_id - request_id)
                 in
                 model, next_request_id
             in
             check model;
             model, request_id)
       in
       let%map () = Harness.close harness in
       check (Model.close model))
;;

(* What the peer sends, as the RPC's parser reads it back. *)
let payload =
  Quickcheck.Generator.map
    (Msgpack.quickcheck_generator ~only_string_keys:false ~only_finite_floats:false)
    ~f:(fun message -> Msgpack.t_of_string_exn (Msgpack.string_of_t_exn message))
;;

let actions =
  let open Quickcheck.Generator in
  let open Let_syntax in
  let params = list payload in
  let target =
    union
      [ map small_non_negative_int ~f:(fun k -> Target.Pending k)
      ; map small_non_negative_int ~f:(fun k -> Target.Answered k)
      ; map (Int.gen_incl 0 0xFFFF_FFFF) ~f:(fun msgid -> Target.Msgid msgid)
      ]
  in
  let result =
    union
      [ map payload ~f:Result.return
      ; (* [Nil] in the error slot reads as a result *)
        filter payload ~f:(fun error -> not (Msgpack.equal error Nil))
        |> map ~f:Result.fail
      ]
  in
  let notification_name =
    union
      [ return note
      ; filter String.quickcheck_generator ~f:(fun name ->
          not (String.equal name barrier))
      ]
  in
  let request_name = union [ of_list [ echo; fail ]; String.quickcheck_generator ] in
  let peer_message =
    weighted_union
      [ ( 3.
        , let%map target
          and result in
          Peer_message.Response { target; result } )
      ; ( 1.
        , let%map method_name = notification_name
          and params in
          Peer_message.Notification { method_name; params } )
      ; ( 1.
        , let%map method_name = request_name
          and params in
          Peer_message.Request { method_name; params } )
      ]
  in
  list
    (union
       [ map params ~f:(fun params -> Action.Call params)
       ; map (list peer_message) ~f:(fun messages -> Action.Peer messages)
       ])
;;

(* Drops actions and messages, and empties payloads, so a failure reads short. *)
let shrinker =
  let open Quickcheck.Shrinker in
  let empty_params = function
    | [] -> Sequence.empty
    | _ :: _ -> Sequence.singleton []
  in
  let peer_message =
    create (fun (message : Peer_message.t) ->
      match message with
      | Response { target; result = Ok result } ->
        if Msgpack.equal result Nil
        then Sequence.empty
        else Sequence.singleton (Peer_message.Response { target; result = Ok Nil })
      | Response { target; result = Error error } ->
        if Msgpack.equal error (Int 0)
        then Sequence.empty
        else Sequence.singleton (Peer_message.Response { target; result = Error (Int 0) })
      | Notification { method_name; params } ->
        Sequence.map (empty_params params) ~f:(fun params ->
          Peer_message.Notification { method_name; params })
      | Request { method_name; params } ->
        Sequence.map (empty_params params) ~f:(fun params ->
          Peer_message.Request { method_name; params }))
  in
  let batch = List.quickcheck_shrinker peer_message in
  List.quickcheck_shrinker
    (create (fun (action : Action.t) ->
       match action with
       | Call params ->
         Sequence.map (empty_params params) ~f:(fun params -> Action.Call params)
       | Peer messages ->
         Sequence.map (shrink batch messages) ~f:(fun messages -> Action.Peer messages)))
;;

(* Without the example, each of 20 seeds found that bug within 24 to 234 trials. *)
let%expect_test "∀ steps. observe rpc ≡ model" =
  let%map () =
    Async_quickcheck.async_test
      actions
      ~trials:1_000
      ~sexp_of:[%sexp_of: Action.t list]
      ~shrinker
      ~examples:
        [ (* One call answered twice in one read. *)
          [ Call []
          ; Peer
              [ Response { target = Pending 0; result = Ok Nil }
              ; Response { target = Answered 0; result = Ok Nil }
              ]
          ]
        ]
      ~f:run
  in
  [%expect {| |}]
;;

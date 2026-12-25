open! Core
module Call = Int
module Sleep = Int

type call =
  { sleeps_below : Int.Set.t
  ; heartbeats : bool
  }
[@@deriving sexp_of]

type t =
  { next_id : int
  ; calls : (Call.t * call) list (* innermost first *)
  ; sleeps : [ `Sent | `Started ] Int.Map.t
  }
[@@deriving sexp_of]

let empty = { next_id = 0; calls = []; sleeps = Int.Map.empty }

let call_received t =
  let started =
    Map.filter t.sleeps ~f:(function
      | `Started -> true
      | `Sent -> false)
  in
  let call = { sleeps_below = Map.key_set started; heartbeats = false } in
  { t with next_id = t.next_id + 1; calls = (t.next_id, call) :: t.calls }, t.next_id
;;

let call_returned t id = { t with calls = List.Assoc.remove t.calls id ~equal:Call.equal }

let sleep_sent t =
  let sleeps = Map.add_exn t.sleeps ~key:t.next_id ~data:`Sent in
  { t with next_id = t.next_id + 1; sleeps }, t.next_id
;;

let sleep_started t id =
  { t with sleeps = Map.change t.sleeps id ~f:(Option.map ~f:(fun _ -> `Started)) }
;;

let sleep_completed t id = { t with sleeps = Map.remove t.sleeps id }

let set_heartbeats t ~f =
  { t with
    calls =
      List.map t.calls ~f:(fun (id, call) -> id, { call with heartbeats = f id call })
  }
;;

let start_heartbeats t id =
  set_heartbeats t ~f:(fun id' call -> call.heartbeats || Call.equal id id')
;;

let stop_heartbeats t id =
  set_heartbeats t ~f:(fun id' call -> call.heartbeats && not (Call.equal id id'))
;;

let stop_all_heartbeats t = set_heartbeats t ~f:(fun _ _ -> false)

let any_sleep_except t sleeps_below =
  not (Set.is_subset (Map.key_set t.sleeps) ~of_:sleeps_below)
;;

let must_await_sleep t id =
  match List.Assoc.find t.calls id ~equal:Call.equal with
  | None -> false
  | Some call -> any_sleep_except t call.sleeps_below
;;

let innermost_must_await_sleep t =
  match t.calls with
  | [] -> not (Map.is_empty t.sleeps)
  | (_, call) :: _ -> any_sleep_except t call.sleeps_below
;;

let next_heartbeat t id =
  match t.calls, List.Assoc.find t.calls id ~equal:Call.equal with
  | (innermost, _) :: _, Some { heartbeats = true; _ } ->
    if Call.equal id innermost && not (must_await_sleep t id) then `Now else `Later
  | _, (None | Some _) -> `Never
;;

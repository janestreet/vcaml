open! Core

(** This module is internal to VCaml. It is used by [Client.t] to decide which heartbeats
    a blocking RPC request must await before we respond to it.

    While Neovim is blocked on a call ([rpcrequest]) we heartbeat it with requests to
    sleep. Neovim handles events while it sleeps, so a timer can make another call then.
    Neovim's stack thus holds both calls and sleeps, and each only completes once
    everything above it has:

    - A call must not await a sleep below it, because that sleep awaits the call.
    - A call must await the sleeps above it. Otherwise a sleep can make another call that
      is still open when our response arrives, and Neovim closes the connection upon an
      out-of-order response.

    Neovim announces each sleep when it starts. Messages arrive in order, so the sleeps
    below a call are those announced, and not completed, when we receive the call. *)

type t [@@deriving sexp_of]

module Call : sig
  type t [@@deriving compare, sexp_of]
end

module Sleep : sig
  type t [@@deriving compare, sexp_of]

  val to_int : t -> int
  val of_int : int -> t
end

val empty : t

(** {2 Events}

    These must be applied in the order in which the messages arrive. *)

val call_received : t -> t * Call.t
val call_returned : t -> Call.t -> t
val sleep_sent : t -> t * Sleep.t
val sleep_started : t -> Sleep.t -> t
val sleep_completed : t -> Sleep.t -> t
val start_heartbeats : t -> Call.t -> t
val stop_heartbeats : t -> Call.t -> t
val stop_all_heartbeats : t -> t

(** {2 Decisions} *)

(** Whether a sleep above this call has yet to complete. *)
val must_await_sleep : t -> Call.t -> bool

(** [must_await_sleep] for the innermost call. Without calls, any sleep counts. *)
val innermost_must_await_sleep : t -> bool

(** Only the innermost call heartbeats, one sleep at a time. *)
val next_heartbeat : t -> Call.t -> [ `Now | `Later | `Never ]

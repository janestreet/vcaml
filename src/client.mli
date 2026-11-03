open Core
open Async
open Import0

(** This module is internal to VCaml. See [Vcaml.Client] for the public interface.

    vcaml --> nvim calls go through [call_nvim_api_fn].

    nvim --> vcaml calls go through functions set up by [register_request_async] or
    [register_request_blocking].

    [block_nvim] uses both: registering an "anonymous" blocking request then using the api
    to ask nvim to call that request. *)

type 'kind t

module Not_connected : sig
  type t

  val name : t -> string
end

module Maybe_connected : sig
  type nonrec 'kind t =
    | Connected of 'kind t
    | Not_connected of Not_connected.t
end

val create : name:string -> on_error:(Vcaml_error.t -> unit) -> Not_connected.t

val connect
  :  ?time_source:Time_source.t
  -> ?timeout:Time_ns.Span.t
  -> Not_connected.t
  -> Reader.t
  -> Writer.t
  -> [ `asynchronous ] t Deferred.Or_error.t

val block_nvim
  :  ?here:Stdlib.Lexing.position
  -> [ `asynchronous ] t
  -> f:([ `blocking ] t -> 'a Deferred.Or_error.t)
  -> 'a Deferred.Or_error.t

val block_nvim'
  :  ?here:Stdlib.Lexing.position
  -> [ `asynchronous ] t
  -> f:([ `blocking ] t -> 'a Deferred.Or_error.t)
  -> [ `Ok of 'a | `Keyboard_interrupted | `Error of Error.t ] Deferred.t

val channel : _ t -> int

module Private : sig
  type 'kind public := 'kind t

  module Callbacks : sig
    type async = [ `asynchronous ] t -> Msgpack.t list -> unit Deferred.Or_error.t

    type blocking =
      run_in_background:
        (?here:Stdlib.Lexing.position
         -> ([ `asynchronous ] public -> unit Deferred.Or_error.t)
         -> unit)
      -> [ `blocking ] t
      -> Msgpack.t list
      -> Msgpack.t Deferred.Or_error.t
  end

  module Not_connected : sig
    type t = Not_connected.t

    val name : t -> string

    (** Used to register ocaml functions that can be called by nvim. See
        [ocaml_from_nvim.mli] and [vcaml_plugin.mli]. *)
    val register_request_async
      :  ?here:Stdlib.Lexing.position
      -> t
      -> name:string
      -> f:Callbacks.async
      -> unit

    (** Used to register ocaml functions that can be called by nvim. See
        [ocaml_from_nvim.mli] and [vcaml_plugin.mli]. *)
    val register_request_blocking
      :  ?here:Stdlib.Lexing.position
      -> t
      -> name:string
      -> f:Callbacks.blocking
      -> on_keyboard_interrupt:(unit -> unit)
      -> unit
  end

  module Message_type : sig
    type ('in_, 'out) t =
      | Request : ('a, 'a) t
      | Notification : ('a, unit) t
  end

  module Method_info : T

  type 'kind t =
    { channel : int Set_once.t (** Guaranteed to be set. *)
    ; name : string
    ; register_request_async :
        ?here:Stdlib.Lexing.position -> string -> f:Callbacks.async -> unit
    ; register_request_blocking :
        ?here:Stdlib.Lexing.position
        -> string
        -> f:Callbacks.blocking
        -> on_keyboard_interrupt:(unit -> unit)
        -> unit
    ; unregister_request_blocking : name:string -> unit
    ; name_anonymous_blocking_request : unit -> string
    ; registered_methods : unit -> Method_info.t String.Map.t
    ; call_nvim_api_fn :
        'a 'b.
        ?here:Stdlib.Lexing.position
        -> ('a, 'b) Message_type.t
        -> 'a Api_result.t
        -> 'b Deferred.Or_error.t
    ; keyboard_interrupts : (unit, read_write) Bvar.t
    ; on_error : Vcaml_error.t -> unit
    ; notify_nvim_of_error : ?here:Stdlib.Lexing.position -> Error.t -> unit Deferred.t
    ; subscription_manager : Subscription_manager.t
    ; close : unit -> unit Deferred.t
    ; vcaml_internal_group_name : string
    ; vcaml_internal_group : int Set_once.t (** Set on first use. *)
    }

  val eq : ('kind public, 'kind t) Type_equal.t

  val nvim_set_client_info
    :  ?here:Stdlib.Lexing.position
    -> 'a t
    -> ?version:Client_info.Version.t
    -> ?attributes:string String.Map.t
    -> ?client_type:Client_info.Client_type.t
    -> unit
    -> unit Deferred.Or_error.t

  val nvim_list_chans
    :  ?here:Stdlib.Lexing.position
    -> _ t
    -> Channel_info.t list Deferred.Or_error.t

  val unregister_blocking_rpc : string
  val before_sending_response_hook_for_tests : (unit -> unit Deferred.t) option ref
  val num_shutdown_callbacks_for_tests : unit -> int Deferred.t
end

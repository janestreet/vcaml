open Core
open Msgpack

(* serialize picks the narrowest format; parse maps uint64 ↦ [Uint64], int64 ↦ [Int64]
   and narrower ↦ [Int]. So the value alone decides the constructor. *)
let canonical_integer (value : Int64.t) : t =
  if Int64.(value >= -0x8000_0000L && value <= 0xFFFF_FFFFL)
  then Int (Int64.to_int_exn value)
  else if Int64.(value < 0L)
  then Int64 value
  else Uint64 value
;;

(* The expected parse ∘ serialize: every integer in its canonical constructor. [Uint64]
   stays: it is always written as uint64. *)
let rec canonical : t -> t = function
  | Int value -> canonical_integer (Int64.of_int value)
  | Int64 value -> canonical_integer value
  | Array values -> Array (List.map values ~f:canonical)
  | Map pairs ->
    Map (List.map pairs ~f:(fun (key, value) -> canonical key, canonical value))
  | (Nil | Uint64 _ | Bool _ | Float _ | String _ | Binary _ | Ext _) as message ->
    message
;;

(* Every encodable value, not only those with parse ∘ serialize ≡ id that
   [Msgpack.quickcheck_generator] draws. Integers span every magnitude, so every integer
   format comes up. Ext type ids are int8: the format has one signed byte for them. *)
let message : t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let bytes = Bytes.gen' Char.quickcheck_generator in
  Quickcheck.Generator.recursive_union
    [ return Nil
    ; (let%map value = Int.quickcheck_generator in
       Int value)
    ; (let%map value = Int64.quickcheck_generator in
       Int64 value)
    ; (let%map value = Int64.quickcheck_generator in
       Uint64 value)
    ; (let%map value = Bool.quickcheck_generator in
       Bool value)
    ; (let%map value = Float.quickcheck_generator in
       Float value)
    ; (let%map value = String.quickcheck_generator in
       String value)
    ; (let%map value = bytes in
       Binary value)
    ; (let%map type_id = Int.gen_incl (-128) 127
       and data = bytes in
       Ext { type_id; data })
    ]
    ~f:(fun message ->
      [ (let%map values = Quickcheck.Generator.list message in
         Array values)
      ; (let%map pairs =
           Quickcheck.Generator.list (Quickcheck.Generator.both message message)
         in
         Map pairs)
      ])
;;

(* To the children of arrays and maps: a failure shrinks to its smallest failing part. *)
let shrinker : t Quickcheck.Shrinker.t =
  Quickcheck.Shrinker.create (function
    | Array values -> Sequence.of_list values
    | Map pairs ->
      Sequence.of_list (List.concat_map pairs ~f:(fun (key, value) -> [ key; value ]))
    | Nil | Int _ | Int64 _ | Uint64 _ | Bool _ | Float _ | String _ | Binary _ | Ext _ ->
      Sequence.empty)
;;

let%test_unit "parse ∘ serialize ≡ canonical" =
  Quickcheck.test
    message
    ~sexp_of:[%sexp_of: t]
    ~shrinker
    ~examples:
      [ (* Some examples where canonical m ≠ m *)
        Int64 (-1L)
      ; Int64 0xFFFF_FFFFL
      ; Int 0x1_0000_0000
      ; Int (-0x8000_0001)
      ]
    ~f:(fun m ->
      [%test_result: t] (t_of_string_exn (string_of_t_exn m)) ~expect:(canonical m))
;;

(* Compares bytes: [Msgpack.equal] equates -0. with 0. and any two nans. *)
let%test_unit "serialize ∘ parse ∘ serialize ≡ serialize" =
  Quickcheck.test
    message
    ~sexp_of:[%sexp_of: t]
    ~shrinker
    ~examples:
      [ Float (-0.)
      ; (* Not [Float.nan], which is 0x7FF8_0000_0000_0001. *)
        Float (Int64.float_of_bits 0xFFF8_0000_0000_0000L)
      ]
    ~f:(fun m ->
      let bytes = string_of_t_exn m in
      [%test_result: string] (string_of_t_exn (t_of_string_exn bytes)) ~expect:bytes)
;;

(* p ⊏ s: p is a strict prefix of s. [Msgpack_rpc] reads a stream, so a message cut
   short at a read boundary must not parse as a whole one. *)
let%test_unit "∀ p ⊏ serialize m. parse p fails" =
  let message_and_prefix =
    let open Quickcheck.Generator.Let_syntax in
    let%bind m = message in
    let bytes = string_of_t_exn m in
    let%map length = Int.gen_incl 0 (String.length bytes - 1) in
    m, String.prefix bytes length
  in
  Quickcheck.test
    message_and_prefix
    ~sexp_of:[%sexp_of: t * string]
    ~f:(fun (_, prefix) ->
      match t_of_string prefix with
      | Error _ -> ()
      | Ok parsed -> raise_s [%message "A strict prefix parsed" (parsed : t)])
;;

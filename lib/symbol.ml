(* Parsed DBN symbol types.  *)

open Core
open Common

type t =
  | Raw of string
  | ID of int
  | Other of Stype.t * string
[@@deriving sexp, equal]

let of_string stype v =
  match stype with
  | Stype.RawSymbol -> Raw v
  | InstrumentId -> ID (Int.of_string v)
  | stype -> Other (stype, v)
;;

let to_string = function
  | Raw s -> s
  | ID i -> Int.to_string i
  | Other (_, s) -> s
;;

let stype = function
  | Raw _ -> Stype.RawSymbol
  | ID _ -> InstrumentId
  | Other (typ, _) -> typ
;;

let to_iobuf ?(len = sym_len) buf t =
  Iobuf.Fill.tail_padded_fixed_string ~padding ~len buf (to_string t)
;;

let of_iobuf ?(len = sym_len) buf stype =
  Iobuf.Consume.tail_padded_fixed_string ~padding ~len buf |> of_string stype
;;

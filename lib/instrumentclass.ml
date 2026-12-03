open Core

type t =
  | Bond
  | Call
  | Future
  | Index
  | Stock
  | Mixed_spread
  | Put
  | Future_spread
  | Option_spread
  | Fx_spot
  | Commodity_spot
[@@deriving sexp, equal, variants]

let to_char = function
  | Bond -> 'B'
  | Call -> 'C'
  | Future -> 'F'
  | Index -> 'I'
  | Stock -> 'K'
  | Mixed_spread -> 'M'
  | Put -> 'P'
  | Future_spread -> 'S'
  | Option_spread -> 'T'
  | Fx_spot -> 'X'
  | Commodity_spot -> 'Y'
;;

let of_char = function
  | 'B' -> Bond
  | 'C' -> Call
  | 'F' -> Future
  | 'I' -> Index
  | 'K' -> Stock
  | 'M' -> Mixed_spread
  | 'P' -> Put
  | 'S' -> Future_spread
  | 'T' -> Option_spread
  | 'X' -> Fx_spot
  | 'Y' -> Commodity_spot
  | c -> raise_s [%message "InstrumentClass.of_char: invalid" ~(c : char)]
;;

let to_iobuf buf t = Iobuf.Fill.char buf (to_char t)
let of_iobuf buf = of_char (Iobuf.Consume.char buf)

open Core

type t =
  | Mbo
  | Mbp1
  | Mbp10
  | Tbbo
  | Trades
  | Ohlcv1S
  | Ohlcv1M
  | Ohlcv1H
  | Ohlcv1D
  | Definition
  | Statistics
  | Status
  | Imbalance
  | OhlcvEod
  | Cmbp1
  | Cbbo1S
  | Cbbo1M
  | Tcbbo
  | Bbo1S
  | Bbo1M
[@@deriving sexp, equal, variants]

let to_int = Variants.to_rank

let of_int i =
  let len = List.length Variants.descriptions in
  if i >= len then invalid_arg "invalid schema" else Obj.magic i
;;

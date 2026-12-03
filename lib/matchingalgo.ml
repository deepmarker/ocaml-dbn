open Core

type t =
  | Undefined
  | Fifo
  | Configurable
  | Pro_rata
  | Fifo_with_lmm
  | Threshold_pro_rata
  | Fifo_with_top_order_and_lmm
  | Threshold_pro_rata_with_lmm
  | Eurodollar_futures
  | Time_pro_rata
  | Institutional_prioritization
  | Allocation
[@@deriving sexp, equal, variants]

let to_char = function
  | Undefined -> ' '
  | Fifo -> 'F'
  | Configurable -> 'K'
  | Pro_rata -> 'C'
  | Fifo_with_lmm -> 'T'
  | Threshold_pro_rata -> 'O'
  | Fifo_with_top_order_and_lmm -> 'S'
  | Threshold_pro_rata_with_lmm -> 'Q'
  | Eurodollar_futures -> 'Y'
  | Time_pro_rata -> 'P'
  | Institutional_prioritization -> 'V'
  | Allocation -> 'A'
;;

let of_char = function
  | ' ' -> Undefined
  | 'F' -> Fifo
  | 'K' -> Configurable
  | 'C' -> Pro_rata
  | 'T' -> Fifo_with_lmm
  | 'O' -> Threshold_pro_rata
  | 'S' -> Fifo_with_top_order_and_lmm
  | 'Q' -> Threshold_pro_rata_with_lmm
  | 'Y' -> Eurodollar_futures
  | 'P' -> Time_pro_rata
  | 'V' -> Institutional_prioritization
  | 'A' -> Allocation
  | c -> raise_s [%message "MatchingAlgo.of_char: invalid" ~(c : char)]
;;

let to_iobuf buf t = Iobuf.Fill.char buf (to_char t)
let of_iobuf buf = of_char (Iobuf.Consume.char buf)

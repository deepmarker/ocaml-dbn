open Core

type t =
  | MBP_0 (* Also used for trades. *)
  | MBP_1
  | MBP_10
  | OHLCV_deprecated
  | Status
  | Definition
  | Imbalance
  | Error
  | Symbol_mapping
  | System
  | Statistics
  | OHLCV_1s
  | OHLCV_1m
  | OHLCV_1h
  | OHLCV_1d
  | OHLCV_eod
  | MBO
  | CMBP_1
  | CBBO_1s
  | CBBO_1m
  | TCBBO
  | BBO_1s
  | BBO_1m
[@@deriving equal, sexp]

let to_int = function
  | MBP_0 -> 0x00
  | MBP_1 -> 0x01
  | MBP_10 -> 0x0A
  | OHLCV_deprecated -> 0x11
  | Status -> 0x12
  | Definition -> 0x13
  | Imbalance -> 0x14
  | Error -> 0x15
  | Symbol_mapping -> 0x16
  | System -> 0x17
  | Statistics -> 0x18
  | OHLCV_1s -> 0x20
  | OHLCV_1m -> 0x21
  | OHLCV_1h -> 0x22
  | OHLCV_1d -> 0x23
  | OHLCV_eod -> 0x24
  | MBO -> 0xA0
  | CMBP_1 -> 0xB1
  | CBBO_1s -> 0xC0
  | CBBO_1m -> 0xC1
  | TCBBO -> 0xC2
  | BBO_1s -> 0xC3
  | BBO_1m -> 0xC4
;;

let of_int = function
  | 0x00 -> MBP_0
  | 0x01 -> MBP_1
  | 0x0A -> MBP_10
  | 0x11 -> OHLCV_deprecated
  | 0x12 -> Status
  | 0x13 -> Definition
  | 0x14 -> Imbalance
  | 0x15 -> Error
  | 0x16 -> Symbol_mapping
  | 0x17 -> System
  | 0x18 -> Statistics
  | 0x20 -> OHLCV_1s
  | 0x21 -> OHLCV_1m
  | 0x22 -> OHLCV_1h
  | 0x23 -> OHLCV_1d
  | 0x24 -> OHLCV_eod
  | 0xA0 -> MBO
  | 0xB1 -> CMBP_1
  | 0xC0 -> CBBO_1s
  | 0xC1 -> CBBO_1m
  | 0xC2 -> TCBBO
  | 0xC3 -> BBO_1s
  | 0xC4 -> BBO_1m
  | v -> raise_s [%message "RType.of_int: invalid record type" ~(v : int)]
;;

let of_iobuf buf = Iobuf.Consume.uint8 buf |> of_int
let to_iobuf buf t = Iobuf.Fill.uint8_trunc buf (to_int t)

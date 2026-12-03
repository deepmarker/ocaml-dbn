open Core
open Common

(* A price level consolidated from multiple venues.  Same size (32
   bytes) as [Bapair.t], but the order counts are replaced by the
   publisher IDs of the venues holding the best bid/ask. *)
type t =
  { bid_px : Price.t option
  ; ask_px : Price.t option
  ; bid_sz : int
  ; ask_sz : int
  ; bid_pb : int
  ; ask_pb : int
  }
[@@deriving sexp, equal]

let empty =
  { bid_px = None; ask_px = None; bid_sz = 0; ask_sz = 0; bid_pb = 0; ask_pb = 0 }
;;

let of_iobuf buf =
  let open Iobuf in
  let bid_px = consume_price_opt buf in
  let ask_px = consume_price_opt buf in
  let bid_sz = Consume.uint32_le buf in
  let ask_sz = Consume.uint32_le buf in
  let bid_pb = Consume.uint16_le buf in
  advance buf 2;
  let ask_pb = Consume.uint16_le buf in
  advance buf 2;
  { bid_px; ask_px; bid_sz; ask_sz; bid_pb; ask_pb }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_price_opt buf t.bid_px;
  fill_price_opt buf t.ask_px;
  Fill.uint32_le_trunc buf t.bid_sz;
  Fill.uint32_le_trunc buf t.ask_sz;
  Fill.uint16_le_trunc buf t.bid_pb;
  Fill.uint16_le_trunc buf 0;
  Fill.uint16_le_trunc buf t.ask_pb;
  Fill.uint16_le_trunc buf 0
;;

open Core
open Common

(* A price level.  Unfilled levels (e.g. the tail of a shallow MBP-10
   book) carry UNDEF_PRICE, hence the optional prices. *)
type t =
  { bid_px : Price.t option
  ; ask_px : Price.t option
  ; bid_sz : int
  ; ask_sz : int
  ; bid_ct : int
  ; ask_ct : int
  }
[@@deriving sexp, equal]

let empty =
  { bid_px = None; ask_px = None; bid_sz = 0; ask_sz = 0; bid_ct = 0; ask_ct = 0 }
;;

let of_iobuf buf =
  let open Iobuf in
  let bid_px = consume_price_opt buf in
  let ask_px = consume_price_opt buf in
  let bid_sz = Consume.uint32_le buf in
  let ask_sz = Consume.uint32_le buf in
  let bid_ct = Consume.uint32_le buf in
  let ask_ct = Consume.uint32_le buf in
  { bid_px; ask_px; bid_sz; ask_sz; bid_ct; ask_ct }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_price_opt buf t.bid_px;
  fill_price_opt buf t.ask_px;
  Fill.uint32_le_trunc buf t.bid_sz;
  Fill.uint32_le_trunc buf t.ask_sz;
  Fill.uint32_le_trunc buf t.bid_ct;
  Fill.uint32_le_trunc buf t.ask_ct
;;

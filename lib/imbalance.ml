open Core
open Common

type t =
  { ts_recv : Time_ns.Alternate_sexp.t
  ; ref_price : Price.t option
  ; auction_time : Time_ns.Alternate_sexp.t option
  ; cont_book_clr_price : Price.t option
  ; auct_interest_clr_price : Price.t option
  ; ssr_filling_price : Price.t option
  ; ind_match_price : Price.t option
  ; upper_collar : Price.t option
  ; lower_collar : Price.t option
  ; paired_qty : int
  ; total_imbalance_qty : int
  ; market_imbalance_qty : int
  ; unpaired_qty : int
  ; auction_type : char
  ; side : Side.t
  ; auction_status : int
  ; freeze_status : int
  ; num_extensions : int
  ; unpaired_side : Side.t
  ; significant_imbalance : char
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let ts_recv = consume_ts buf in
  let ref_price = consume_price_opt buf in
  let auction_time = consume_ts_opt buf in
  let cont_book_clr_price = consume_price_opt buf in
  let auct_interest_clr_price = consume_price_opt buf in
  let ssr_filling_price = consume_price_opt buf in
  let ind_match_price = consume_price_opt buf in
  let upper_collar = consume_price_opt buf in
  let lower_collar = consume_price_opt buf in
  let paired_qty = Consume.uint32_le buf in
  let total_imbalance_qty = Consume.uint32_le buf in
  let market_imbalance_qty = Consume.uint32_le buf in
  let unpaired_qty = Consume.uint32_le buf in
  let auction_type = Consume.char buf in
  let side = Side.of_iobuf buf in
  let auction_status = Consume.uint8 buf in
  let freeze_status = Consume.uint8 buf in
  let num_extensions = Consume.uint8 buf in
  let unpaired_side = Side.of_iobuf buf in
  let significant_imbalance = Consume.char buf in
  advance buf 1;
  { ts_recv
  ; ref_price
  ; auction_time
  ; cont_book_clr_price
  ; auct_interest_clr_price
  ; ssr_filling_price
  ; ind_match_price
  ; upper_collar
  ; lower_collar
  ; paired_qty
  ; total_imbalance_qty
  ; market_imbalance_qty
  ; unpaired_qty
  ; auction_type
  ; side
  ; auction_status
  ; freeze_status
  ; num_extensions
  ; unpaired_side
  ; significant_imbalance
  }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_ts buf t.ts_recv;
  fill_price_opt buf t.ref_price;
  fill_ts_opt buf t.auction_time;
  fill_price_opt buf t.cont_book_clr_price;
  fill_price_opt buf t.auct_interest_clr_price;
  fill_price_opt buf t.ssr_filling_price;
  fill_price_opt buf t.ind_match_price;
  fill_price_opt buf t.upper_collar;
  fill_price_opt buf t.lower_collar;
  Fill.uint32_le_trunc buf t.paired_qty;
  Fill.uint32_le_trunc buf t.total_imbalance_qty;
  Fill.uint32_le_trunc buf t.market_imbalance_qty;
  Fill.uint32_le_trunc buf t.unpaired_qty;
  Fill.char buf t.auction_type;
  Side.to_iobuf buf t.side;
  Fill.uint8_trunc buf t.auction_status;
  Fill.uint8_trunc buf t.freeze_status;
  Fill.uint8_trunc buf t.num_extensions;
  Side.to_iobuf buf t.unpaired_side;
  Fill.char buf t.significant_imbalance;
  Fill.tail_padded_fixed_string ~padding ~len:1 buf ""
;;

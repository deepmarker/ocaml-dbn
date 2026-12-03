open Core
open Common

(* Open, high, low, close and volume, for all the ohlcv-* schemas. *)
type t =
  { open_ : Price.t option
  ; high : Price.t option
  ; low : Price.t option
  ; close : Price.t option
  ; volume : int
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let open_ = consume_price_opt buf in
  let high = consume_price_opt buf in
  let low = consume_price_opt buf in
  let close = consume_price_opt buf in
  let volume = Consume.uint64_le_exn buf in
  { open_; high; low; close; volume }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_price_opt buf t.open_;
  fill_price_opt buf t.high;
  fill_price_opt buf t.low;
  fill_price_opt buf t.close;
  Fill.uint64_le_trunc buf t.volume
;;

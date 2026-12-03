open Core
open Common

(* Consolidated market-by-price with a book depth of 1 (the cmbp-1
   schema).  Note the layout differs from [Mbp.t]: [depth] is replaced
   by a reserved byte and there are four reserved bytes before the
   level array, in place of [sequence]. *)
type t =
  { px : Price.t option
  ; sz : int
  ; action : Action.t
  ; side : Side.t
  ; flags : Flag.t list
  ; ts_recv : Time_ns.Alternate_sexp.t
  ; ts_in_delta : Time_ns.Span.t
  ; levels : Cbapair.t list
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let px = consume_price_opt buf in
  let sz = Consume.uint32_le buf in
  let action = Action.of_iobuf buf in
  let side = Side.of_iobuf buf in
  let flags = Flag.of_iobuf buf in
  advance buf 1;
  let ts_recv = consume_ts buf in
  let ts_in_delta = Consume.int32_le buf |> Time_ns.Span.of_int_ns in
  advance buf 4;
  let levels = [ Cbapair.of_iobuf buf ] in
  { px; sz; action; side; flags; ts_recv; ts_in_delta; levels }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_price_opt buf t.px;
  Fill.uint32_le_trunc buf t.sz;
  Action.to_iobuf buf t.action;
  Side.to_iobuf buf t.side;
  Flag.to_iobuf buf t.flags;
  Fill.uint8_trunc buf 0;
  fill_ts buf t.ts_recv;
  Time_ns.Span.to_int_ns t.ts_in_delta |> Fill.int32_le_trunc buf;
  Fill.uint32_le_trunc buf 0;
  List.iter t.levels ~f:(Cbapair.to_iobuf buf)
;;

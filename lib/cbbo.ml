open Core
open Common

(* Consolidated BBO (the cbbo-1s, cbbo-1m and tcbbo schemas).  Same
   shape as [Bbo.t] but with a consolidated level and an 8-byte
   reserved gap in place of [seq]. *)
type t =
  { px : Price.t option
  ; sz : int
  ; side : Side.t
  ; flags : Flag.t list
  ; ts_recv : Time_ns.Alternate_sexp.t
  ; levels : Cbapair.t list
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let px = consume_price_opt buf in
  let sz = Consume.uint32_le buf in
  advance buf 1;
  let side = Side.of_iobuf buf in
  let flags = Flag.of_iobuf buf in
  advance buf 1;
  let ts_recv = consume_ts buf in
  advance buf 8;
  let levels = [ Cbapair.of_iobuf buf ] in
  { px; sz; side; flags; ts_recv; levels }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_price_opt buf t.px;
  Fill.uint32_le_trunc buf t.sz;
  Fill.uint8_trunc buf 0;
  Side.to_iobuf buf t.side;
  Flag.to_iobuf buf t.flags;
  Fill.uint8_trunc buf 0;
  fill_ts buf t.ts_recv;
  Fill.uint64_le_trunc buf 0;
  List.iter t.levels ~f:(Cbapair.to_iobuf buf)
;;

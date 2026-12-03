open Core
open Common

type t =
  { px : Price.t
  ; sz : int
  ; side : Side.t
  ; flags : Flag.t list
  ; ts_recv : Time_ns.Alternate_sexp.t
  ; seq : int
  ; pair : Bapair.t
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let px = consume_price buf in
  let sz = Consume.uint32_le buf in
  let _ : int = Consume.uint8 buf in
  let side = Side.of_iobuf buf in
  let flags = Flag.of_iobuf buf in
  let _ : int = Consume.uint8 buf in
  let ts_recv = Consume.uint64_le_exn buf |> Time_ns.of_int_ns_since_epoch in
  let _ : int = Consume.uint32_le buf in
  let seq = Consume.uint32_le buf in
  let pair = Bapair.of_iobuf buf in
  { px; sz; side; flags; ts_recv; seq; pair }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_price buf t.px;
  Fill.uint32_le_trunc buf t.sz;
  Fill.uint8_trunc buf 0;
  Side.to_iobuf buf t.side;
  Flag.to_iobuf buf t.flags;
  Fill.uint8_trunc buf 0;
  Time_ns.to_int_ns_since_epoch t.ts_recv |> Fill.uint64_le_trunc buf;
  Fill.uint32_le_trunc buf 0;
  Fill.uint32_le_trunc buf t.seq;
  Bapair.to_iobuf buf t.pair
;;

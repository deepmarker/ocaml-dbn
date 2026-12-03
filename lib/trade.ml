open Core
open Common

type t =
  { px : Price.t
  ; sz : int
  ; action : Action.t
  ; side : Side.t
  ; flags : Flag.t list
  ; depth : int
  ; ts_recv : Time_ns.Alternate_sexp.t
  ; ts_in_delta : Time_ns.Span.t (* diff between ts_recv *)
  ; seq : int
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let px = consume_price buf in
  let sz = Consume.uint32_le buf in
  let action = Action.of_iobuf buf in
  let side = Side.of_iobuf buf in
  let flags = Flag.of_iobuf buf in
  let depth = Consume.uint8 buf in
  let ts_recv = Consume.uint64_le_exn buf |> Time_ns.of_int_ns_since_epoch in
  (* Signed, as the encoder writes it and DBN defines it: a receive clock
     behind the venue's gives a negative transit. *)
  let ts_in_delta = Consume.int32_le buf |> Time_ns.Span.of_int_ns in
  let seq = Consume.uint32_le buf in
  { px; sz; action; side; flags; depth; ts_recv; ts_in_delta; seq }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_price buf t.px;
  Fill.int32_le_trunc buf t.sz;
  Action.to_iobuf buf t.action;
  Side.to_iobuf buf t.side;
  Flag.to_iobuf buf t.flags;
  Fill.uint8_trunc buf t.depth;
  Time_ns.to_int_ns_since_epoch t.ts_recv |> Fill.uint64_le_trunc buf;
  Time_ns.Span.to_int_ns t.ts_in_delta |> Fill.uint32_le_trunc buf;
  Fill.uint32_le_trunc buf t.seq
;;

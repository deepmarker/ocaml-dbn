open Core
open Common

type t =
  { order_id : int64
  ; price : Price.t
  ; sz : int
  ; flags : Flag.t list
  ; channel_id : int
  ; action : Action.t
  ; side : Side.t
  ; ts_recv : Time_ns.Alternate_sexp.t
  ; ts_in_delta : int
  ; sequence : int
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let order_id = Consume.int64_t_le buf in
  let price = consume_price buf in
  let sz = Consume.uint32_le buf in
  let flags = Flag.of_iobuf buf in
  let channel_id = Consume.uint8 buf in
  let action = Action.of_iobuf buf in
  let side = Side.of_iobuf buf in
  let ts_recv = Consume.uint64_le_exn buf |> Time_ns.of_int_ns_since_epoch in
  let ts_in_delta = Consume.int32_le buf in
  let sequence = Consume.uint32_le buf in
  { order_id; price; sz; flags; channel_id; action; side; ts_recv; ts_in_delta; sequence }
;;

let to_iobuf buf t =
  let open Iobuf in
  Fill.int64_t_le buf t.order_id;
  fill_price buf t.price;
  Fill.uint32_le_trunc buf t.sz;
  Flag.to_iobuf buf t.flags;
  Fill.uint8_trunc buf t.channel_id;
  Action.to_iobuf buf t.action;
  Side.to_iobuf buf t.side;
  Time_ns.to_int_ns_since_epoch t.ts_recv |> Fill.uint64_le_trunc buf;
  Fill.int32_le_trunc buf t.ts_in_delta;
  Fill.uint32_le_trunc buf t.sequence
;;

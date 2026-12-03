open Core
open Common

type t =
  { ts_recv : Time_ns.Alternate_sexp.t
  ; ts_ref : Time_ns.Alternate_sexp.t option
  ; price : Price.t option
  ; quantity : int option
  ; sequence : int
  ; ts_in_delta : Time_ns.Span.t
  ; typ : Stattype.t
  ; channel_id : int
  ; update_action : [ `New | `Delete ]
  ; flags : int
  }
[@@deriving sexp, equal]

type _ typ =
  | Px : Price.t typ
  | Qty : int typ

let px = Px
let qty = Qty

let get : type a. a typ -> t -> a =
  fun typ t ->
  match typ with
  | Px -> Option.value_exn t.price
  | Qty -> Option.value_exn t.quantity
;;

let create
      ?ts_ref
      ?price
      ?quantity
      ?(sequence = 0)
      ?(channel_id = 0)
      ?(update_action = `New)
      ?(flags = 0)
      ?(ts_in_delta = Time_ns.Span.zero)
      typ
      ts_recv
  =
  { ts_recv
  ; ts_ref
  ; price
  ; quantity
  ; sequence
  ; ts_in_delta
  ; typ
  ; channel_id
  ; update_action
  ; flags
  }
;;

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let ts_recv = consume_ts buf in
  let ts_ref = consume_ts_opt buf in
  let price = consume_price_opt buf in
  let quantity = Consume.int64_t_le buf in
  let quantity =
    if Int64.(quantity = max_value) then None else Some (Int64.to_int_exn quantity)
  in
  let sequence = Consume.uint32_le buf in
  let ts_in_delta = Consume.int32_le buf |> Time_ns.Span.of_int_ns in
  let typ = Stattype.of_iobuf buf in
  let channel_id = Consume.uint16_le buf in
  let update_action =
    match Consume.uint8 buf with
    | 1 -> `New
    | 2 -> `Delete
    | _ -> failwith "invalid update action"
  in
  let flags = Consume.uint8 buf in
  advance buf 18;
  { ts_recv
  ; ts_ref
  ; price
  ; quantity
  ; sequence
  ; ts_in_delta
  ; typ
  ; channel_id
  ; update_action
  ; flags
  }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_ts buf t.ts_recv;
  fill_ts_opt buf t.ts_ref;
  fill_price_opt buf t.price;
  (match t.quantity with
   | None -> Fill.int64_t_le buf Int64.max_value
   | Some q -> Fill.int64_le buf q);
  Fill.uint32_le_trunc buf t.sequence;
  Time_ns.Span.to_int_ns t.ts_in_delta |> Fill.int32_le_trunc buf;
  Fill.uint16_le_trunc buf (Stattype.to_int t.typ);
  Fill.uint16_le_trunc buf t.channel_id;
  Fill.uint8_trunc
    buf
    (match t.update_action with
     | `New -> 1
     | `Delete -> 2);
  Fill.uint8_trunc buf t.flags;
  Fill.tail_padded_fixed_string ~padding:'\x00' ~len:18 buf ""
;;

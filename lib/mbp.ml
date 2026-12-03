open Core
open Common

(* Market-by-price.  The fixed part is shared by [Mbp1Msg] (the mbp-1 /
   tbbo schemas, one level) and [Mbp10Msg] (mbp-10, ten levels); the
   two differ only in the length of the trailing level array. *)
type t =
  { px : Price.t option
  ; sz : int
  ; action : Action.t
  ; side : Side.t
  ; flags : Flag.t list
  ; depth : int
  ; ts_recv : Time_ns.Alternate_sexp.t
  ; ts_in_delta : Time_ns.Span.t
  ; seq : int
  ; levels : Bapair.t list
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf ~num_levels buf =
  let open Iobuf in
  let px = consume_price_opt buf in
  let sz = Consume.uint32_le buf in
  let action = Action.of_iobuf buf in
  let side = Side.of_iobuf buf in
  let flags = Flag.of_iobuf buf in
  let depth = Consume.uint8 buf in
  let ts_recv = consume_ts buf in
  let ts_in_delta = Consume.int32_le buf |> Time_ns.Span.of_int_ns in
  let seq = Consume.uint32_le buf in
  (* Sequentially: [List.init] does not specify evaluation order. *)
  let levels =
    let rec loop acc n =
      if n = 0 then List.rev acc else loop (Bapair.of_iobuf buf :: acc) (pred n)
    in
    loop [] num_levels
  in
  { px; sz; action; side; flags; depth; ts_recv; ts_in_delta; seq; levels }
;;

let to_iobuf buf t =
  let open Iobuf in
  fill_price_opt buf t.px;
  Fill.uint32_le_trunc buf t.sz;
  Action.to_iobuf buf t.action;
  Side.to_iobuf buf t.side;
  Flag.to_iobuf buf t.flags;
  Fill.uint8_trunc buf t.depth;
  fill_ts buf t.ts_recv;
  Time_ns.Span.to_int_ns t.ts_in_delta |> Fill.int32_le_trunc buf;
  Fill.uint32_le_trunc buf t.seq;
  List.iter t.levels ~f:(Bapair.to_iobuf buf)
;;

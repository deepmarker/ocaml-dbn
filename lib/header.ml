open Core

type t =
  { rtype : Rtype.t
  ; publisher_id : int
  ; instrument_id : int
  ; ts_evt : Time_ns.Alternate_sexp.t
  }
[@@deriving equal, sexp, fields]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let len = Consume.uint8 buf in
  let rtype = Rtype.of_iobuf buf in
  let publisher_id = Consume.uint16_le buf in
  let instrument_id = Consume.uint32_le buf in
  let ts_evt = Consume.uint64_le_exn buf |> Time_ns.of_int_ns_since_epoch in
  len, { rtype; publisher_id; instrument_id; ts_evt }
;;

(* len is unfilled at this point! *)
let to_iobuf buf hdr =
  let open Iobuf in
  Fill.uint8_trunc buf 0;
  Rtype.to_iobuf buf hdr.rtype;
  Fill.uint16_le_trunc buf hdr.publisher_id;
  Fill.uint32_le_trunc buf hdr.instrument_id;
  Fill.uint64_le_trunc buf (Time_ns.to_int_ns_since_epoch hdr.ts_evt)
;;

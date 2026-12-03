open Core
open Common

type kind =
  | System
  | Error
[@@deriving sexp, equal]

(* [ErrorMsg] carries a 302-byte message followed by [code] and
   [is_last]; [SystemMsg] a 303-byte message followed by [code]
   alone.  Both payloads are therefore 304 bytes. *)
let err_len = 302
let sys_len = 303

type t =
  { msg : string
  ; code : int
  ; is_last : bool
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf kind =
  let open Iobuf in
  match kind with
  | System ->
    let msg = Consume.tail_padded_fixed_string ~padding ~len:sys_len buf in
    let code = Consume.uint8 buf in
    { msg; code; is_last = false }
  | Error ->
    let msg = Consume.tail_padded_fixed_string ~padding ~len:err_len buf in
    let code = Consume.uint8 buf in
    let is_last = Consume.uint8 buf in
    { msg; code; is_last = is_last <> 0 }
;;

let to_iobuf buf t kind =
  let open Iobuf in
  match kind with
  | System ->
    Fill.tail_padded_fixed_string ~padding ~len:sys_len buf t.msg;
    Fill.uint8_trunc buf t.code
  | Error ->
    Fill.tail_padded_fixed_string ~padding ~len:err_len buf t.msg;
    Fill.uint8_trunc buf t.code;
    Fill.uint8_trunc buf (if t.is_last then 1 else 0)
;;

open Core
open Common

let read_n buf n ~f =
  let open Iobuf in
  let rec loop a n =
    if n > 0
    then (
      let sym = f buf in
      loop (sym :: a) (pred n))
    else List.rev a
  in
  loop [] n
;;

let padding = '\x00'

module Mapping = struct
  type t =
    { start : Date.t
    ; stop : Date.t
    ; sym : Symbol.t
    }
  [@@deriving sexp, equal]

  let of_iobuf ~sym_len stype buf =
    let open Iobuf in
    let start = Consume.uint32_le buf in
    let stop = Consume.uint32_le buf in
    let sym = Symbol.of_iobuf ~len:sym_len buf stype in
    let start = Date.of_string (Int.to_string start) in
    let stop = Date.of_string (Int.to_string stop) in
    { start; stop; sym }
  ;;

  let to_iobuf ~sym_len buf t =
    let open Iobuf in
    Fill.uint32_le_trunc buf (Date.to_string_iso8601_basic t.start |> Int.of_string);
    Fill.uint32_le_trunc buf (Date.to_string_iso8601_basic t.stop |> Int.of_string);
    Symbol.to_iobuf ~len:sym_len buf t.sym
  ;;
end

module Symbols = struct
  type t =
    { resolved : string list
    ; partial : string list
    ; not_found : string list
    ; mappings : (string * Mapping.t list) list
    }
  [@@deriving sexp, equal]

  (* [sym_len] is the width read from the metadata header (22 in DBN
     v1, 71 since v2) -- never assume [Common.sym_len]. *)
  let of_iobuf ~sym_len stype buf =
    let open Iobuf in
    let cstr = Consume.tail_padded_fixed_string ~padding ~len:sym_len in
    let num_syms = Consume.uint32_le buf in
    let resolved = read_n buf num_syms ~f:cstr in
    let num_partial = Consume.uint32_le buf in
    let partial = read_n buf num_partial ~f:cstr in
    let num_not_found = Consume.uint32_le buf in
    let not_found = read_n buf num_not_found ~f:cstr in
    let num_mappings = Consume.uint32_le buf in
    let mappings =
      read_n buf num_mappings ~f:(fun buf ->
        let rawsym = cstr buf in
        let num_ival = Consume.uint32_le buf in
        rawsym, read_n buf num_ival ~f:(Mapping.of_iobuf ~sym_len stype))
    in
    { resolved; partial; not_found; mappings }
  ;;

  let to_iobuf buf t len =
    let open Iobuf in
    Fill.uint32_le_trunc buf (List.length t.resolved);
    List.iter t.resolved ~f:(Fill.tail_padded_fixed_string buf ~padding ~len);
    Fill.uint32_le_trunc buf (List.length t.partial);
    List.iter t.partial ~f:(Fill.tail_padded_fixed_string buf ~padding ~len);
    Fill.uint32_le_trunc buf (List.length t.not_found);
    List.iter t.not_found ~f:(Fill.tail_padded_fixed_string buf ~padding ~len);
    Fill.uint32_le_trunc buf (List.length t.mappings);
    List.iter t.mappings ~f:(fun (rawsym, mappings) ->
      Fill.tail_padded_fixed_string ~padding ~len buf rawsym;
      Fill.uint32_le_trunc buf (List.length mappings);
      List.iter mappings ~f:(Mapping.to_iobuf ~sym_len:len buf))
  ;;
end

(* Symbol width and reserved-padding length both changed in v2, and v1
   carries an extra deprecated [record_count] field. *)
let sym_len_v1 = 22
let reserved_len_v1 = 47
let reserved_len = 53

type t =
  { version : int
  ; dataset : string
  ; schema : Schema.t option (* None = mix of schemas.*)
  ; start : Time_ns.Alternate_sexp.t
  ; stop : Time_ns.Alternate_sexp.t option
  ; limit : int
  ; stype_in : Stype.t option
  ; stype_out : Stype.t
  ; ts_out : bool
  ; sym_len : int
  ; sch_def : string
  ; symbols : Symbols.t
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let magic = Consume.stringo buf ~len:4 in
  let version = Char.to_int magic.[3] in
  let _len = Consume.uint32_le buf in
  (* Iobuf.resize buf ~len; *)
  let dataset = Consume.tail_padded_fixed_string buf ~padding ~len:16 in
  let schema = Consume.uint16_le buf in
  let start = consume_ts buf in
  let stop = consume_ts_opt buf in
  let limit = Consume.uint64_le_exn buf in
  (* v1 has a deprecated record_count here. *)
  if version = 1 then advance buf 8;
  let stype_in = Stype.of_iobuf_opt buf in
  let stype_out = Stype.of_iobuf buf in
  let ts_out = Consume.uint8 buf in
  (* v1 does not carry the symbol width on the wire; it is implied. *)
  let sym_len = if version = 1 then sym_len_v1 else Consume.uint16_le buf in
  let reserved = if version = 1 then reserved_len_v1 else reserved_len in
  let _padding = Consume.tail_padded_fixed_string ~padding ~len:reserved buf in
  let sch_def_len = Consume.uint32_le buf in
  let sch_def = Consume.stringo ~len:sch_def_len buf in
  let symbols = Symbols.of_iobuf ~sym_len stype_out buf in
  (* [%test_eq: int] 1 (List.length symbols.resolved); *)
  (* [%test_eq: int] 0 (Iobuf.length_lo buf); *)
  (* [%test_eq: int] 0 (Iobuf.length buf); *)
  (* Create the record. *)
  let schema = if schema = (1 lsl 16) - 1 then None else Some (Schema.of_int schema) in
  let ts_out = ts_out > 0 in
  { version
  ; dataset
  ; schema
  ; start
  ; stop
  ; limit
  ; stype_in
  ; stype_out
  ; ts_out
  ; sym_len
  ; sch_def
  ; symbols
  }
;;

let to_iobuf_header buf version len =
  let open Iobuf in
  Fill.stringo buf "DBN";
  Fill.uint8_trunc buf version;
  Fill.uint32_le_trunc buf len
;;

let to_iobuf_payload t buf =
  let open Iobuf in
  Fill.tail_padded_fixed_string buf t.dataset ~padding ~len:16;
  Fill.uint16_le_trunc
    buf
    (match t.schema with
     | None -> (1 lsl 16) - 1
     | Some v -> Schema.to_int v);
  fill_ts buf t.start;
  fill_ts_opt buf t.stop;
  Fill.uint64_le_trunc buf t.limit;
  (* v1 has a deprecated record_count here. *)
  if t.version = 1 then Fill.uint64_le_trunc buf 0;
  Stype.to_iobuf_opt buf t.stype_in;
  Stype.to_iobuf buf t.stype_out;
  Fill.uint8_trunc buf (if t.ts_out then 1 else 0);
  if t.version > 1 then Fill.uint16_le_trunc buf t.sym_len;
  let reserved = if t.version = 1 then reserved_len_v1 else reserved_len in
  Fill.tail_padded_fixed_string buf ~padding ~len:reserved "";
  Fill.uint32_le_trunc buf (String.length t.sch_def);
  Fill.stringo buf t.sch_def;
  Symbols.to_iobuf buf t.symbols t.sym_len
;;

(* We need to first produce the payload, compute its size, then print
   the final metadata. *)
let to_iobuf buf t =
  let open Iobuf in
  to_iobuf_payload t buf;
  flip_lo buf;
  let payload = Consume.stringo buf in
  reset buf;
  to_iobuf_header buf t.version (String.length payload);
  Fill.stringo buf payload
;;

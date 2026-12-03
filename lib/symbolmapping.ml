open Core
open Common

(* Databento's [SymbolMappingMsg]. The interval bounds are the DBN
   open-ended sentinel [UNDEF_TIMESTAMP] (u64::MAX) when absent, which
   [consume_ts_opt] / [fill_ts_opt] already encode as [None].

   Identity lives in the *record header*, not in this payload:
   [dbn]'s [PitSymbolMap] keys on [hd.instrument_id] and takes the
   symbol from [sym_out], whose stype the crate documents as always
   [RawSymbol]. A producer therefore writes the registry ID in the
   header and the raw exchange symbol in [sym_out]; [sym_in] restates
   the ID so the record is readable on its own. *)
type t =
  { sym_in : Symbol.t
  ; sym_out : Symbol.t
  ; start : Time_ns.Alternate_sexp.t option
  ; stop : Time_ns.Alternate_sexp.t option
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf ?(len = sym_len) buf =
  let stype_in = Stype.of_iobuf buf in
  let stype_in_sym = Iobuf.Consume.tail_padded_fixed_string ~padding ~len buf in
  let stype_out = Stype.of_iobuf buf in
  let stype_out_sym = Iobuf.Consume.tail_padded_fixed_string ~padding ~len buf in
  let start = consume_ts_opt buf in
  let stop = consume_ts_opt buf in
  let sym_in = Symbol.of_string stype_in stype_in_sym in
  let sym_out = Symbol.of_string stype_out stype_out_sym in
  { sym_in; sym_out; start; stop }
;;

let to_iobuf ?(len = sym_len) buf t =
  Stype.to_iobuf buf (Symbol.stype t.sym_in);
  Symbol.to_iobuf ~len buf t.sym_in;
  Stype.to_iobuf buf (Symbol.stype t.sym_out);
  Symbol.to_iobuf ~len buf t.sym_out;
  fill_ts_opt buf t.start;
  fill_ts_opt buf t.stop
;;

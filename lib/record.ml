open Core

type payload =
  | Mbo of Mbo.t
  | Trade of Trade.t
  | Mbp1 of Mbp.t
  | Mbp10 of Mbp.t
  | BBO of Bbo.t
  | Cmbp1 of Cmbp.t
  | Cbbo of Cbbo.t
  | Ohlcv of Ohlcv.t
  | Status of Status.t
  | Imbalance of Imbalance.t
  | Statistics of Statistics.t
  | Instrument of Instrument.t
  | Error of Errormsg.t
  | System of Errormsg.t
  | Symbol_mapping of Symbolmapping.t
[@@deriving sexp, equal, variants]

type t =
  { h : Header.t
  ; p : payload
  }
[@@deriving sexp, equal]

let statistics ~publisher_id ~instrument_id ~ts_evt stats =
  let rtype = Rtype.Statistics in
  let h = Header.Fields.create ~rtype ~publisher_id ~instrument_id ~ts_evt in
  { h; p = Statistics stats }
;;

(* One book update, as market-by-price data carried in the market-by-order
   record: MBO has no fixed level array, so full depth survives where an
   [Mbp10] row would truncate it to ten, and the venue's own action is
   preserved instead of being re-derived from a snapshot diff.

   [Flag.F_MBP] says the row is price-aggregated -- there is no order id
   behind it, which is what every price-level venue sends. [Flag.F_LAST]
   marks the final row of one venue message, so a consumer can tell where an
   atomic update ends; [Flag.F_SNAPSHOT] marks rows belonging to a snapshot
   rather than a delta. *)
let mbo ~publisher_id ~instrument_id ~ts_evt t =
  let rtype = Rtype.MBO in
  let h = Header.Fields.create ~rtype ~publisher_id ~instrument_id ~ts_evt in
  { h; p = Mbo t }
;;

(* An execution. [Rtype.MBP_0] is the trades schema: the same record
   layout as a book update with no levels attached, which is why the
   payload is [Trade.t] and the rtype says MBP-0. *)
let trade ~publisher_id ~instrument_id ~ts_evt t =
  let rtype = Rtype.MBP_0 in
  let h = Header.Fields.create ~rtype ~publisher_id ~instrument_id ~ts_evt in
  { h; p = Trade t }
;;

(* One top-of-book event. [Mbp.to_iobuf] writes whatever levels it is
   given while a reader takes exactly one for [MBP_1], so any other count
   would desynchronise the stream after this record: refused here. *)
let mbp1 ~publisher_id ~instrument_id ~ts_evt (t : Mbp.t) =
  let nlevels = List.length t.levels in
  if nlevels <> 1 then invalid_argf "Record.mbp1: %d levels, MBP-1 has one" nlevels ();
  let rtype = Rtype.MBP_1 in
  let h = Header.Fields.create ~rtype ~publisher_id ~instrument_id ~ts_evt in
  { h; p = Mbp1 t }
;;

(* The one place the symbol-mapping wire convention is fixed, so no
   producer has to re-derive it.

   - [instrument_id] goes in the header: that is where [dbn]'s
     [PitSymbolMap] reads it from.
   - [sym_out] is the raw exchange symbol with stype [RawSymbol], which
     the crate documents as invariant for this record; [sym_in] restates
     the ID so the payload is self-describing.
   - [start] / [stop] are the registry validity interval; [None] is the
     open-ended [UNDEF_TIMESTAMP] sentinel.
   - [publisher_id] is the producer's own publisher. Databento writes 0
     here ("symbol mappings aren't publisher-specific"), but a
     producer's datasets may share one stream, so the mapping has to
     say which dataset it belongs to. Nothing in the crate reads the field.
   - [ts_evt] is when the mapping is announced, not [start]: it must be
     monotonic with the market records it precedes on the same
     publication. *)
let symbol_mapping ~publisher_id ~instrument_id ~ts_evt ~raw_symbol ~start ~stop =
  let rtype = Rtype.Symbol_mapping in
  let h = Header.Fields.create ~rtype ~publisher_id ~instrument_id ~ts_evt in
  let p =
    Symbol_mapping
      { Symbolmapping.sym_in = Symbol.ID instrument_id
      ; sym_out = Symbol.Raw raw_symbol
      ; start
      ; stop
      }
  in
  { h; p }
;;

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

(* In V3, Added 8-byte alignment padding to the end of metadata *)

let of_iobuf buf =
  let _len, h = Header.of_iobuf buf in
  let p =
    match h.rtype with
    | MBO -> Mbo (Mbo.of_iobuf buf)
    | MBP_0 -> Trade (Trade.of_iobuf buf)
    | MBP_1 -> Mbp1 (Mbp.of_iobuf ~num_levels:1 buf)
    | MBP_10 -> Mbp10 (Mbp.of_iobuf ~num_levels:10 buf)
    | BBO_1s | BBO_1m -> BBO (Bbo.of_iobuf buf)
    | CMBP_1 -> Cmbp1 (Cmbp.of_iobuf buf)
    | CBBO_1s | CBBO_1m | TCBBO -> Cbbo (Cbbo.of_iobuf buf)
    | OHLCV_deprecated | OHLCV_1s | OHLCV_1m | OHLCV_1h | OHLCV_1d | OHLCV_eod ->
      Ohlcv (Ohlcv.of_iobuf buf)
    | Status -> Status (Status.of_iobuf buf)
    | Imbalance -> Imbalance (Imbalance.of_iobuf buf)
    | Statistics -> Statistics (Statistics.of_iobuf buf)
    | Definition -> Instrument (Instrument.of_iobuf buf)
    | Error -> Error (Errormsg.of_iobuf buf Errormsg.Error)
    | System -> System (Errormsg.of_iobuf buf Errormsg.System)
    | Symbol_mapping -> Symbol_mapping (Symbolmapping.of_iobuf buf)
  in
  { h; p }
;;

(* A record header stores its length as a u8 counting 4-byte units. *)
let max_bytes = 255 * 4

(* In order to know the length, we need to write it first, take its
   length, and write header after.*)
let to_iobuf buf { h; p } =
  let lo1 = Iobuf.length_lo buf in
  Header.to_iobuf buf h;
  (match p with
   | Mbo r -> Mbo.to_iobuf buf r
   | Trade r -> Trade.to_iobuf buf r
   | Mbp1 r | Mbp10 r -> Mbp.to_iobuf buf r
   | BBO r -> Bbo.to_iobuf buf r
   | Cmbp1 r -> Cmbp.to_iobuf buf r
   | Cbbo r -> Cbbo.to_iobuf buf r
   | Ohlcv r -> Ohlcv.to_iobuf buf r
   | Status r -> Status.to_iobuf buf r
   | Imbalance r -> Imbalance.to_iobuf buf r
   | Statistics r -> Statistics.to_iobuf buf r
   | Instrument r -> Instrument.to_iobuf buf r
   | Error r -> Errormsg.to_iobuf buf r Errormsg.Error
   | System r -> Errormsg.to_iobuf buf r Errormsg.System
   | Symbol_mapping r -> Symbolmapping.to_iobuf buf r);
  let lo2 = Iobuf.length_lo buf in
  let len = lo2 - lo1 in
  (* The length is a u8 counting 4-byte units, so 1020 bytes is the
     format's ceiling on one record. [uint8_trunc] wraps rather than
     failing, so a longer record used to write a plausible small length
     and hand a decoder a stream it would misparse from that point on
     -- silent corruption, and the harder kind to trace back. *)
  if len > max_bytes
  then
    raise_s
      [%message
        "DBN record exceeds the format's maximum length"
          (len : int)
          (max_bytes : int)
          ~rtype:(h.rtype : Rtype.t)];
  Iobuf.rewind buf;
  Iobuf.advance buf lo1;
  (* Write size *)
  Iobuf.Fill.uint8_trunc buf (len / 4);
  Iobuf.advance buf (pred len)
;;

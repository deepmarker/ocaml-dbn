open Core

(* Records written straight into bytes, for a producer on a hot path.

   Building a [Record.t] for every book level and handing the list to
   [Record.to_iobuf] costs a header record, a payload record, a variant, a
   boxed price, a flag list and a cons per row, all of which the encoder
   immediately takes apart again. These write the same bytes from the
   fields themselves. Each layout is fixed per rtype, so the length byte is
   known up front rather than measured after the fact.

   The layouts are [Header.to_iobuf] followed by [Mbo.to_iobuf],
   [Trade.to_iobuf] or [Mbp.to_iobuf] with one [Bapair]; test_dbn checks
   byte for byte that the two agree. The unchecked setters write the low
   bytes of an out-of-range value, as the [_trunc] fills there do. *)

type t =
  { mutable buf : Bigstring.t
  ; mutable len : int
  ; mutable records : int
  }

let create ?(capacity = 1 lsl 16) () =
  { buf = Bigstring.create (Int.max capacity Record.max_bytes); len = 0; records = 0 }
;;

let buffer t = t.buf
let length t = t.len
let records t = t.records

let reset t =
  t.len <- 0;
  t.records <- 0
;;

let truncate t ~length ~records =
  if length < 0 || length > t.len || records < 0 || records > t.records
  then invalid_argf "Dbn.Writer.truncate: %d bytes, %d records" length records ();
  t.len <- length;
  t.records <- records
;;

let grow t n =
  let capacity = Int.max (t.len + n) (2 * Bigstring.length t.buf) in
  let buf = Bigstring.create capacity in
  Bigstring.blit ~src:t.buf ~src_pos:0 ~dst:buf ~dst_pos:0 ~len:t.len;
  t.buf <- buf
;;

let[@inline] reserve t n = if t.len + n > Bigstring.length t.buf then grow t n

let[@inline] header buf ~pos ~size ~rtype ~publisher_id ~instrument_id ~ts_evt =
  Bigstring.unsafe_set_uint8 buf ~pos (size / 4);
  Bigstring.unsafe_set_uint8 buf ~pos:(pos + 1) (Rtype.to_int rtype);
  Bigstring.unsafe_set_uint16_le buf ~pos:(pos + 2) publisher_id;
  Bigstring.unsafe_set_uint32_le buf ~pos:(pos + 4) instrument_id;
  Bigstring.unsafe_set_int64_le buf ~pos:(pos + 8) (Time_ns.to_int_ns_since_epoch ts_evt)
;;

let[@inline] char buf ~pos c = Bigstring.unsafe_set_uint8 buf ~pos (Char.to_int c)

let[@inline] commit t size =
  t.len <- t.len + size;
  t.records <- t.records + 1
;;

let mbo_size = 56

let mbo
      t
      ~publisher_id
      ~instrument_id
      ~ts_evt
      ~order_id
      ~price
      ~sz
      ~flags
      ~channel_id
      ~action
      ~side
      ~ts_recv
      ~ts_in_delta
      ~sequence
  =
  reserve t mbo_size;
  let buf = t.buf
  and pos = t.len in
  header buf ~pos ~size:mbo_size ~rtype:MBO ~publisher_id ~instrument_id ~ts_evt;
  Bigstring.unsafe_set_int64_t_le buf ~pos:(pos + 16) order_id;
  Bigstring.unsafe_set_int64_t_le buf ~pos:(pos + 24) price;
  Bigstring.unsafe_set_uint32_le buf ~pos:(pos + 32) sz;
  Bigstring.unsafe_set_uint8 buf ~pos:(pos + 36) (Flag.to_int flags);
  Bigstring.unsafe_set_uint8 buf ~pos:(pos + 37) channel_id;
  char buf ~pos:(pos + 38) (Action.to_char action);
  char buf ~pos:(pos + 39) (Side.to_char side);
  Bigstring.unsafe_set_int64_le
    buf
    ~pos:(pos + 40)
    (Time_ns.to_int_ns_since_epoch ts_recv);
  Bigstring.unsafe_set_int32_le buf ~pos:(pos + 48) ts_in_delta;
  Bigstring.unsafe_set_uint32_le buf ~pos:(pos + 52) sequence;
  commit t mbo_size
;;

(* The fields [Trade] and [Mbp] share, from [px] to [seq]. *)
let[@inline] book_event
               buf
               ~pos
               ~price
               ~sz
               ~action
               ~side
               ~flags
               ~depth
               ~ts_recv
               ~ts_in_delta
               ~sequence
  =
  Bigstring.unsafe_set_int64_t_le buf ~pos:(pos + 16) price;
  Bigstring.unsafe_set_uint32_le buf ~pos:(pos + 24) sz;
  char buf ~pos:(pos + 28) (Action.to_char action);
  char buf ~pos:(pos + 29) (Side.to_char side);
  Bigstring.unsafe_set_uint8 buf ~pos:(pos + 30) (Flag.to_int flags);
  Bigstring.unsafe_set_uint8 buf ~pos:(pos + 31) depth;
  Bigstring.unsafe_set_int64_le
    buf
    ~pos:(pos + 32)
    (Time_ns.to_int_ns_since_epoch ts_recv);
  Bigstring.unsafe_set_int32_le buf ~pos:(pos + 40) ts_in_delta;
  Bigstring.unsafe_set_uint32_le buf ~pos:(pos + 44) sequence
;;

let trade_size = 48

let trade
      t
      ~publisher_id
      ~instrument_id
      ~ts_evt
      ~price
      ~sz
      ~action
      ~side
      ~flags
      ~depth
      ~ts_recv
      ~ts_in_delta
      ~sequence
  =
  reserve t trade_size;
  let buf = t.buf
  and pos = t.len in
  header buf ~pos ~size:trade_size ~rtype:MBP_0 ~publisher_id ~instrument_id ~ts_evt;
  book_event
    buf
    ~pos
    ~price
    ~sz
    ~action
    ~side
    ~flags
    ~depth
    ~ts_recv
    ~ts_in_delta
    ~sequence;
  commit t trade_size
;;

let mbp1_size = 80

let mbp1
      t
      ~publisher_id
      ~instrument_id
      ~ts_evt
      ~price
      ~sz
      ~action
      ~side
      ~flags
      ~depth
      ~ts_recv
      ~ts_in_delta
      ~sequence
      ~bid_px
      ~ask_px
      ~bid_sz
      ~ask_sz
      ~bid_ct
      ~ask_ct
  =
  reserve t mbp1_size;
  let buf = t.buf
  and pos = t.len in
  header buf ~pos ~size:mbp1_size ~rtype:MBP_1 ~publisher_id ~instrument_id ~ts_evt;
  book_event
    buf
    ~pos
    ~price
    ~sz
    ~action
    ~side
    ~flags
    ~depth
    ~ts_recv
    ~ts_in_delta
    ~sequence;
  Bigstring.unsafe_set_int64_t_le buf ~pos:(pos + 48) bid_px;
  Bigstring.unsafe_set_int64_t_le buf ~pos:(pos + 56) ask_px;
  Bigstring.unsafe_set_uint32_le buf ~pos:(pos + 64) bid_sz;
  Bigstring.unsafe_set_uint32_le buf ~pos:(pos + 68) ask_sz;
  Bigstring.unsafe_set_uint32_le buf ~pos:(pos + 72) bid_ct;
  Bigstring.unsafe_set_uint32_le buf ~pos:(pos + 76) ask_ct;
  commit t mbp1_size
;;

(* Records written by something else -- a C reader that makes them from a venue's
   frame -- straight into this buffer. [reserve_raw] makes room for [n] bytes and
   says where they go; [commit_raw] accounts for the bytes the writer found there,
   a whole number of records, each of which says its own length in its first byte
   (in 4-byte words), so the records are counted as they are walked. *)
let reserve_raw t n =
  if n < 0 then invalid_argf "Dbn.Writer.reserve_raw: %d bytes" n ();
  reserve t n;
  t.buf, t.len
;;

let commit_raw t ~bytes =
  if bytes < 0 || t.len + bytes > Bigstring.length t.buf
  then invalid_argf "Dbn.Writer.commit_raw: %d bytes" bytes ();
  let stop = t.len + bytes in
  let rec count pos records =
    if pos = stop
    then records
    else (
      let words = Bigstring.unsafe_get_uint8 t.buf ~pos in
      if words = 0 || pos + (4 * words) > stop
      then invalid_argf "Dbn.Writer.commit_raw: no record at byte %d" (pos - t.len) ()
      else count (pos + (4 * words)) (records + 1))
  in
  let records = count t.len 0 in
  t.len <- stop;
  t.records <- t.records + records
;;

(* Any other record goes through its encoder, into the same buffer. *)
let record t r =
  reserve t Record.max_bytes;
  let io = Iobuf.of_bigstring t.buf ~pos:t.len ~len:(Bigstring.length t.buf - t.len) in
  Record.to_iobuf io r;
  t.len <- t.len + Iobuf.length_lo io;
  t.records <- t.records + 1
;;

(* Read back with the ordinary decoder, one record per length byte, so what
   a test or a record-list caller sees is what went on the wire. *)
let to_records ?(pos = 0) ?len t =
  let stop = pos + Option.value len ~default:(t.len - pos) in
  if pos < 0 || stop > t.len || pos > stop
  then invalid_argf "Dbn.Writer.to_records: [%d, %d) of %d bytes" pos stop t.len ();
  let rec loop pos acc =
    if pos >= stop
    then List.rev acc
    else (
      let size = 4 * Bigstring.get_uint8 t.buf ~pos in
      if size = 0 || pos + size > stop
      then failwithf "Dbn.Writer.to_records: bad record length %d at %d" size pos ();
      loop (pos + size) (Record.of_iobuf (Iobuf.of_bigstring t.buf ~pos ~len:size) :: acc))
  in
  loop pos []
;;

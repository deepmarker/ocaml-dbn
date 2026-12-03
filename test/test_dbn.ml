open Core
open Alcotest
open Dbn
open Zstandard

let zstd = Streaming.Decompression.create ()
let len = 4096 * 4096
let o = Bigstring.create len

let decompress inbuf outbuf =
  let open Streaming in
  let outpos = ref 0 in
  let inlen = Bigstring.length inbuf in
  let outlen = Bigstring.length outbuf in
  let rec loop inpos inlen =
    let outlen = outlen - !outpos in
    let nbR, nbW =
      Decompression.decompress zstd ~inbuf ~inpos ~inlen ~outbuf ~outpos:!outpos ~outlen
    in
    outpos := !outpos + nbW;
    if nbR < inpos then loop (inpos + nbR) (inlen - nbR)
  in
  loop 0 inlen;
  !outpos
;;

let decompress inbuf outbuf =
  let b = Iobuf.Consume.bigstringo inbuf in
  let len = decompress b o in
  Iobuf.Fill.bigstringo outbuf o ~len;
  Iobuf.flip_lo outbuf
;;

let files =
  [ "data/test_data.bbo-1s.v3.dbn.zst"
  ; "data/test_data.bbo-1m.v3.dbn.zst"
  ; "data/test_data.trades.v3.dbn.zst"
  ; "data/test_data.statistics.v3.dbn.zst"
  ; "data/test_data.definition.v3.dbn.zst"
  ; "data/test_data.mbo.v3.dbn.zst"
  ; "data/test_data.mbp-1.v3.dbn.zst"
  ; "data/test_data.mbp-10.v3.dbn.zst"
  ; "data/test_data.tbbo.v3.dbn.zst"
  ; "data/test_data.cmbp-1.v3.dbn.zst"
  ; "data/test_data.cbbo-1s.v3.dbn.zst"
  ; "data/test_data.ohlcv-1s.v3.dbn.zst"
  ; "data/test_data.ohlcv-1m.v3.dbn.zst"
  ; "data/test_data.ohlcv-1h.v3.dbn.zst"
  ; "data/test_data.ohlcv-1d.v3.dbn.zst"
  ; "data/test_data.status.v3.dbn.zst"
  ; "data/test_data.imbalance.v3.dbn.zst"
  ]
;;

let buf = Iobuf.create ~len
let global = Iobuf.create ~len
let metadata = testable Metadata.pp Metadata.equal
let record = testable Record.pp Record.equal

let roundtrip fn () =
  Iobuf.reset buf;
  Iobuf.reset global;
  let content = In_channel.read_all fn in
  Iobuf.Fill.stringo global content;
  Iobuf.flip_lo global;
  (* decomp zst files. *)
  (match Filename.check_suffix fn ".zst" with
   | true -> decompress global buf
   | false -> Iobuf.Blit.blito ~src:global ~dst:buf ());
  (* Iobuf.Blit.blito ~src:global ~dst:buf (); *)
  (* let buf = Iobuf.of_string content in *)
  Format.printf "total file has len %d@." (Iobuf.length buf);
  (* let inlen = Iobuf.length buf in *)
  let meta = Metadata.of_iobuf buf in
  let readlen = Iobuf.length_lo buf in
  (* check int "readlen" inlen readlen; *)
  Iobuf.reset global;
  Metadata.to_iobuf global meta;
  let meta_len = Iobuf.length_lo global in
  let padding =
    match meta_len mod 8 with
    | 0 -> 0
    | n -> 8 - n
  in
  Format.printf "add meta padding %d bytes@." padding;
  let outlen = Iobuf.length_lo global in
  check int "length" readlen outlen;
  Iobuf.flip_lo global;
  let meta2 = Metadata.of_iobuf global in
  check metadata fn meta meta2;
  (* V3: advance by padding bytes *)
  Iobuf.advance buf padding;
  (* [limit] is the query limit, not a record count: read to the end. *)
  let n = ref 0 in
  while Iobuf.length buf > 0 do
    let r = Record.of_iobuf buf in
    incr n;
    Iobuf.reset global;
    Record.to_iobuf global r;
    Iobuf.flip_lo global;
    let r2 = Record.of_iobuf global in
    check record "r" r r2
  done;
  (* Some upstream fixtures (ohlcv-1d) carry metadata and no records. *)
  Format.printf "%s: %d records@." fn !n
;;

let roundtrip = List.map files ~f:(fun fn -> test_case fn `Quick (roundtrip fn))

let mbo_roundtrip () =
  let timestamp = Time_ns.of_int_ns_since_epoch 1_596_761_252_447_999_954 in
  let expected =
    { Record.h =
        { Header.rtype = RType.MBO
        ; publisher_id = 2
        ; instrument_id = 962_421_640
        ; ts_evt = timestamp
        }
    ; p =
        Record.Mbo
          { Mbo.order_id = 0L
          ; price = Dbn.Price.of_string "0.1461"
          ; sz = 3_184
          ; flags = [ Flag.F_SNAPSHOT; Flag.F_MBP; Flag.F_BAD_TS_RECV ]
          ; channel_id = 0
          ; action = Action.Add
          ; side = Side.B
          ; ts_recv = timestamp
          ; ts_in_delta = 0
          ; sequence = 2
          }
    }
  in
  let buffer = Iobuf.create ~len:56 in
  Record.to_iobuf buffer expected;
  Iobuf.flip_lo buffer;
  check int "record length" 14 (Iobuf.Peek.uint8 buffer ~pos:0);
  check record "MBO record" expected (Record.of_iobuf buffer)
;;

(* Pins the [SymbolMappingMsg] wire contract against the [dbn] crate:
   the registry ID lives in the header (that is what [PitSymbolMap]
   keys on), [sym_out] is the [RawSymbol]-typed raw symbol, and an
   open-ended interval is [UNDEF_TIMESTAMP] (u64::MAX), not a clamped
   [Time_ns] maximum. *)
let symbol_mapping_layout () =
  let ts_evt = Time_ns.of_int_ns_since_epoch 1_596_761_252_447_999_954 in
  let start = Time_ns.of_int_ns_since_epoch 1_500_000_000_000_000_000 in
  let expected =
    Record.symbol_mapping
      ~publisher_id:32772 (* BFU_WS *)
      ~instrument_id:1234
      ~ts_evt
      ~raw_symbol:"BTCUSDT"
      ~start:(Some start)
      ~stop:None
  in
  let buffer = Iobuf.create ~len:256 in
  Record.to_iobuf buffer expected;
  Iobuf.flip_lo buffer;
  (* 16 header + 2 * (1 stype + 71 symbol) + 2 * 8 timestamps = 176. *)
  check int "encoded length" 176 (Iobuf.length buffer);
  check int "length units of 4" 44 (Iobuf.Peek.uint8 buffer ~pos:0);
  check int "rtype" 0x16 (Iobuf.Peek.uint8 buffer ~pos:1);
  check int "publisher_id" 32772 (Iobuf.Peek.uint16_le buffer ~pos:2);
  check int "instrument_id in header" 1234 (Iobuf.Peek.uint32_le buffer ~pos:4);
  check int "stype_in is instrument_id" 0 (Iobuf.Peek.uint8 buffer ~pos:16);
  check int "stype_out is raw_symbol" 1 (Iobuf.Peek.uint8 buffer ~pos:88);
  check
    string
    "sym_out"
    "BTCUSDT"
    (Iobuf.Peek.tail_padded_fixed_string ~padding:'\x00' ~len:71 buffer ~pos:89);
  check
    int64
    "open-ended stop is UNDEF_TIMESTAMP"
    (-1L)
    (Iobuf.Peek.int64_t_le buffer ~pos:168);
  check record "symbol mapping record" expected (Record.of_iobuf buffer)
;;

(* The length field is a u8 in 4-byte units. A record past that ceiling
   used to write a wrapped length that a decoder would accept, then
   misparse every record after it. *)
let record_length_ceiling () =
  let long = String.make 400 'x' in
  let r =
    Dbn.Record.symbol_mapping
      ~publisher_id:1
      ~instrument_id:1
      ~ts_evt:Time_ns.epoch
      ~raw_symbol:long
      ~start:None
      ~stop:None
  in
  let buf = Iobuf.create ~len:(4 * Dbn.Record.max_bytes) in
  match Dbn.Record.to_iobuf buf r with
  | () -> Alcotest.fail "expected an oversized record to raise"
  | exception _ -> ()
;;

(* A consumer resolving the stream on its own, with no IH. *)
module SM = Dbn.Symbol_map

let t0 = Time_ns.of_string_with_utc_offset "2026-01-01 00:00:00Z"
let mins n = Time_ns.add t0 (Time_ns.Span.of_int_min n)
let pub_id = 32772 (* BFU_WS *)

let mapping ?stop ~instrument_id ~raw_symbol ~start () =
  Dbn.Record.symbol_mapping
    ~publisher_id:pub_id
    ~instrument_id
    ~ts_evt:(Option.value start ~default:t0)
    ~raw_symbol
    ~start
    ~stop
;;

let stat ~instrument_id ~ts =
  Dbn.Record.statistics
    ~publisher_id:pub_id
    ~instrument_id
    ~ts_evt:ts
    (Dbn.Statistics.create Dbn.Stattype.OpenInterest ts)
;;

let symbol_map_resolves () =
  let m = SM.create () in
  Alcotest.(check bool)
    "a market record is not a mapping"
    false
    (SM.on_record m (stat ~instrument_id:7 ~ts:(mins 1)));
  Alcotest.(check (option string))
    "nothing announced yet"
    None
    (SM.resolve m (stat ~instrument_id:7 ~ts:(mins 1)));
  Alcotest.(check bool)
    "absorbs a mapping"
    true
    (SM.on_record m (mapping ~instrument_id:7 ~raw_symbol:"BTCUSDT" ~start:(Some t0) ()));
  Alcotest.(check (option string))
    "resolves"
    (Some "BTCUSDT")
    (SM.resolve m (stat ~instrument_id:7 ~ts:(mins 1)))
;;

(* IDs are dataset-scoped, so a subscriber watching two streams must not
   let one venue's ID 7 answer for the other's. *)
let symbol_map_publisher_scoped () =
  let m = SM.create () in
  ignore
    (SM.on_record m (mapping ~instrument_id:7 ~raw_symbol:"BTCUSDT" ~start:(Some t0) ())
     : bool);
  Alcotest.(check (option string))
    "same publisher"
    (Some "BTCUSDT")
    (SM.find m ~publisher_id:pub_id ~instrument_id:7 ~ts:(mins 1));
  Alcotest.(check (option string))
    "another publisher's ID 7 is not this one"
    None
    (SM.find m ~publisher_id:32768 ~instrument_id:7 ~ts:(mins 1))
;;

(* The point of keeping the interval bounds: records either side of a
   rename resolve to the symbol each was published under. *)
let symbol_map_event_time () =
  let m = SM.create () in
  ignore
    (SM.on_record
       m
       (mapping ~instrument_id:7 ~raw_symbol:"OLD" ~start:(Some t0) ~stop:(mins 10) ())
     : bool);
  ignore
    (SM.on_record
       m
       (mapping ~instrument_id:8 ~raw_symbol:"NEW" ~start:(Some (mins 10)) ())
     : bool);
  Alcotest.(check (option string))
    "before the rename"
    (Some "OLD")
    (SM.resolve m (stat ~instrument_id:7 ~ts:(mins 5)));
  Alcotest.(check (option string))
    "after it"
    (Some "NEW")
    (SM.resolve m (stat ~instrument_id:8 ~ts:(mins 20)));
  (* Half-open: the closing instant belongs to the successor. *)
  Alcotest.(check (option string))
    "old identity is over"
    None
    (SM.resolve m (stat ~instrument_id:7 ~ts:(mins 10)));
  Alcotest.(check (option string))
    "and did not exist before it began"
    None
    (SM.resolve m (stat ~instrument_id:8 ~ts:(mins 5)))
;;

(* A live publisher re-announces after a reconnect, and announces again
   when an interval gains an end. Neither may accumulate duplicates. *)
let symbol_map_reannounce () =
  let m = SM.create () in
  let open_ = mapping ~instrument_id:7 ~raw_symbol:"BTCUSDT" ~start:(Some t0) () in
  ignore (SM.on_record m open_ : bool);
  ignore (SM.on_record m open_ : bool);
  Alcotest.(check int) "one identity" 1 (SM.length m);
  Alcotest.(check int) "both counted" 2 (SM.mappings_seen m);
  (match SM.to_alist m with
   | [ (_, [ _ ]) ] -> ()
   | l -> Alcotest.failf "expected one interval, got %d" (List.length l));
  ignore
    (SM.on_record
       m
       (mapping
          ~instrument_id:7
          ~raw_symbol:"BTCUSDT"
          ~start:(Some t0)
          ~stop:(mins 10)
          ())
     : bool);
  (match SM.to_alist m with
   | [ (_, [ i ]) ] ->
     Alcotest.(check bool) "the close replaced the open row" true (Option.is_some i.stop)
   | l -> Alcotest.failf "expected one interval, got %d" (List.length l));
  Alcotest.(check (option string))
    "and now applies"
    None
    (SM.resolve m (stat ~instrument_id:7 ~ts:(mins 20)))
;;

(* Prices at the edge of the int64 range.

   A DBN price is the decimal scaled by 1e9 into an int64, and the top
   quarter of that range does not fit OCaml's 63-bit [int]. Encoding and
   decoding both went through it, so a price above about 4.6e9 raised on
   the way out, and [Int64.max_value] -- DBN's own undefined-price
   sentinel -- raised on the way in wherever a required price field was
   read. Both are round-tripped through a real record here rather than
   through the helpers, which the interface does not expose. *)
let mbo_with_price px =
  let timestamp = Time_ns.of_int_ns_since_epoch 1_596_761_252_447_999_954 in
  { Record.h =
      { Header.rtype = RType.MBO
      ; publisher_id = 2
      ; instrument_id = 1
      ; ts_evt = timestamp
      }
  ; p =
      Record.Mbo
        { Mbo.order_id = 0L
        ; price = Dbn.Price.of_string px
        ; sz = 1
        ; flags = []
        ; channel_id = 0
        ; action = Action.Add
        ; side = Side.B
        ; ts_recv = timestamp
        ; ts_in_delta = 0
        ; sequence = 1
        }
  }
;;

let price_round_trip () =
  let check_px name px =
    let expected = mbo_with_price px in
    let buffer = Iobuf.create ~len:56 in
    Record.to_iobuf buffer expected;
    Iobuf.flip_lo buffer;
    check record name expected (Record.of_iobuf buffer)
  in
  (* 9e9 scaled by 1e9 is 9e18, past 2^62 and well past OCaml's int. *)
  check_px "a price OCaml's int cannot hold" "9000000000";
  check_px "one just past the old ceiling" "4700000000";
  check_px "and an ordinary one" "79420.7"
;;

(* [Price.of_bigdecimal] is what every venue encoder now goes through to
   put a decimal parsed out of JSON onto the wire, so the two properties
   a consumer used to test of its own copy belong to it. *)
let price_of_bigdecimal_full_width () =
  check
    int64
    "does not narrow through OCaml int"
    4_750_000_000_000_000_000L
    (Price.of_bigdecimal (Bigdecimal.of_string "4750000000") |> Price.to_fixed)
;;

let price_of_bigdecimal_rounds () =
  check
    int64
    "rounds to DBN scale"
    1_234_567_892L
    (Price.of_bigdecimal (Bigdecimal.of_string "1.2345678916") |> Price.to_fixed)
;;

(* The f64 a consumer stores its trade prices as. Exact here, since
   these are small enough to be; the lossiness only shows further out. *)
let price_to_float () =
  check
    (float 0.)
    "scales by 1e-9"
    79420.7
    (Price.of_fixed 79_420_700_000_000L |> Price.to_float);
  check
    (float 0.)
    "and a negative one"
    (-1.5)
    (Price.of_fixed (-1_500_000_000L) |> Price.to_float)
;;

(* The writer duplicates three layouts the encoders already define, so it is
   held to them byte for byte, over fields drawn from each one's whole wire
   range -- and what it writes has to read back as the record it stands
   for. *)
let encoded r =
  let buf = Iobuf.create ~len:Record.max_bytes in
  Record.to_iobuf buf r;
  Iobuf.flip_lo buf;
  Iobuf.to_string buf
;;

let written w = Bigstring.To_string.sub (Writer.buffer w) ~pos:0 ~len:(Writer.length w)

let writer_matches_encoder () =
  let st = Random.State.make [| 20260914 |] in
  let u n = Random.State.int_incl st 0 ((1 lsl n) - 1) in
  let i32 () = Random.State.int_incl st (-(1 lsl 31)) ((1 lsl 31) - 1) in
  let int64 () = Random.State.int64_incl st Int64.min_value Int64.max_value in
  let ts () = Time_ns.of_int_ns_since_epoch (Random.State.int_incl st 0 Int.max_value) in
  let pick xs = List.nth_exn xs (Random.State.int st (List.length xs)) in
  let flags () =
    List.filter
      Flag.
        [ F_LAST
        ; F_TOB
        ; F_SNAPSHOT
        ; F_MBP
        ; F_BAD_TS_RECV
        ; F_MAYBE_BAD_BOOK
        ; F_PUBLISHER_SPECIFIC
        ]
      ~f:(fun _ -> Random.State.bool st)
  in
  let action () = pick Action.[ Add; Modify; Cancel; Clear; Trade; Fill ] in
  let side () = pick Side.[ A; B; N ] in
  let price_opt () =
    if Random.State.int st 4 = 0 then None else Some (Price.of_fixed (int64 ()))
  in
  let fixed = function
    | None -> Price.undef
    | Some p -> Price.to_fixed p
  in
  let agrees what w r =
    check string (what ^ ": bytes") (encoded r) (written w);
    match Writer.to_records w with
    | [ back ] -> check bool (what ^ ": reads back") true (Record.equal back r)
    | rs -> failf "%s: %d records read back" what (List.length rs)
  in
  for _ = 1 to 2_000 do
    let publisher_id = u 16
    and instrument_id = u 32
    and ts_evt = ts () in
    let mbo =
      { Mbo.order_id = int64 ()
      ; price = Price.of_fixed (int64 ())
      ; sz = u 32
      ; flags = flags ()
      ; channel_id = u 8
      ; action = action ()
      ; side = side ()
      ; ts_recv = ts ()
      ; ts_in_delta = i32 ()
      ; sequence = u 32
      }
    in
    let w = Writer.create () in
    Writer.mbo
      w
      ~publisher_id
      ~instrument_id
      ~ts_evt
      ~order_id:mbo.order_id
      ~price:(Price.to_fixed mbo.price)
      ~sz:mbo.sz
      ~flags:mbo.flags
      ~channel_id:mbo.channel_id
      ~action:mbo.action
      ~side:mbo.side
      ~ts_recv:mbo.ts_recv
      ~ts_in_delta:mbo.ts_in_delta
      ~sequence:mbo.sequence;
    agrees "mbo" w (Record.mbo ~publisher_id ~instrument_id ~ts_evt mbo);
    let trade =
      { Trade.px = Price.of_fixed (int64 ())
      ; sz = u 32
      ; action = action ()
      ; side = side ()
      ; flags = flags ()
      ; depth = u 8
      ; ts_recv = ts ()
      ; ts_in_delta = Time_ns.Span.of_int_ns (i32 ())
      ; seq = u 32
      }
    in
    let w = Writer.create () in
    Writer.trade
      w
      ~publisher_id
      ~instrument_id
      ~ts_evt
      ~price:(Price.to_fixed trade.px)
      ~sz:trade.sz
      ~action:trade.action
      ~side:trade.side
      ~flags:trade.flags
      ~depth:trade.depth
      ~ts_recv:trade.ts_recv
      ~ts_in_delta:(Time_ns.Span.to_int_ns trade.ts_in_delta)
      ~sequence:trade.seq;
    agrees "trade" w (Record.trade ~publisher_id ~instrument_id ~ts_evt trade);
    let level =
      { Bapair.bid_px = price_opt ()
      ; ask_px = price_opt ()
      ; bid_sz = u 32
      ; ask_sz = u 32
      ; bid_ct = u 32
      ; ask_ct = u 32
      }
    in
    let mbp =
      { Mbp.px = price_opt ()
      ; sz = u 32
      ; action = action ()
      ; side = side ()
      ; flags = flags ()
      ; depth = u 8
      ; ts_recv = ts ()
      ; ts_in_delta = Time_ns.Span.of_int_ns (i32 ())
      ; seq = u 32
      ; levels = [ level ]
      }
    in
    let w = Writer.create () in
    Writer.mbp1
      w
      ~publisher_id
      ~instrument_id
      ~ts_evt
      ~price:(fixed mbp.px)
      ~sz:mbp.sz
      ~action:mbp.action
      ~side:mbp.side
      ~flags:mbp.flags
      ~depth:mbp.depth
      ~ts_recv:mbp.ts_recv
      ~ts_in_delta:(Time_ns.Span.to_int_ns mbp.ts_in_delta)
      ~sequence:mbp.seq
      ~bid_px:(fixed level.bid_px)
      ~ask_px:(fixed level.ask_px)
      ~bid_sz:level.bid_sz
      ~ask_sz:level.ask_sz
      ~bid_ct:level.bid_ct
      ~ask_ct:level.ask_ct;
    agrees "mbp1" w (Record.mbp1 ~publisher_id ~instrument_id ~ts_evt mbp)
  done
;;

let writer_buffer () =
  let w = Writer.create ~capacity:0 () in
  let ts = Time_ns.epoch in
  let row sequence =
    Writer.mbo
      w
      ~publisher_id:1
      ~instrument_id:2
      ~ts_evt:ts
      ~order_id:3L
      ~price:4L
      ~sz:5
      ~flags:[ F_MBP ]
      ~channel_id:0
      ~action:Modify
      ~side:B
      ~ts_recv:ts
      ~ts_in_delta:0
      ~sequence
  in
  for i = 1 to 100 do
    row i
  done;
  check int "grown to hold every row" (100 * 56) (Writer.length w);
  check int "counted" 100 (Writer.records w);
  (* A record written through the encoder lands after them. *)
  Writer.record
    w
    (Record.statistics
       ~publisher_id:1
       ~instrument_id:2
       ~ts_evt:ts
       (Statistics.create Stattype.OpenInterest ts));
  check int "one more" 101 (List.length (Writer.to_records w));
  Writer.truncate w ~length:(10 * 56) ~records:10;
  let sequences =
    List.map (Writer.to_records w) ~f:(function
      | { p = Mbo m; _ } -> m.sequence
      | _ -> -1)
  in
  check (list int) "the first ten survive" (List.init 10 ~f:succ) sequences;
  check int "a range" 3 (List.length (Writer.to_records w ~pos:(2 * 56) ~len:(3 * 56)));
  Writer.reset w;
  check int "empty" 0 (List.length (Writer.to_records w))
;;

(* Records made elsewhere and put in the buffer where [reserve_raw] says are
   the ones the writer would have written, counted as records. *)
let writer_raw () =
  let src = Writer.create () in
  let trade i =
    Writer.trade
      src
      ~publisher_id:1
      ~instrument_id:42
      ~ts_evt:(Time_ns.of_int_ns_since_epoch (1_000_000 * i))
      ~price:(Int64.of_int (i * 1000))
      ~sz:i
      ~action:Trade
      ~side:B
      ~flags:[]
      ~depth:0
      ~ts_recv:(Time_ns.of_int_ns_since_epoch (2_000_000 * i))
      ~ts_in_delta:i
      ~sequence:i
  in
  for i = 1 to 3 do
    trade i
  done;
  let bytes = Writer.length src in
  let dst = Writer.create ~capacity:16 () in
  let before = Writer.records dst in
  let buf, pos = Writer.reserve_raw dst bytes in
  Bigstring.blit ~src:(Writer.buffer src) ~src_pos:0 ~dst:buf ~dst_pos:pos ~len:bytes;
  Writer.commit_raw dst ~bytes;
  Alcotest.(check int) "records counted" 3 (Writer.records dst - before);
  Alcotest.(check string) "bytes" (written src) (written dst);
  (* a second batch lands after the first, in a buffer that had to grow *)
  let buf, pos = Writer.reserve_raw dst bytes in
  Bigstring.blit ~src:(Writer.buffer src) ~src_pos:0 ~dst:buf ~dst_pos:pos ~len:bytes;
  Writer.commit_raw dst ~bytes;
  Alcotest.(check int) "records after a second batch" 6 (Writer.records dst);
  Alcotest.(check int) "length" (2 * bytes) (Writer.length dst);
  (* a commit that does not end on a record boundary is refused, and leaves
     the writer as it was *)
  let _ = Writer.reserve_raw dst bytes in
  (match Writer.commit_raw dst ~bytes:(bytes - 1) with
   | () -> Alcotest.fail "a torn record should be refused"
   | exception Invalid_argument _ -> ());
  Alcotest.(check int) "still 6 records" 6 (Writer.records dst)
;;

let () =
  run
    "dbn"
    [ "roundtrip", roundtrip
    ; "MBO", [ test_case "serialize and parse" `Quick mbo_roundtrip ]
    ; ( "Writer"
      , [ test_case "writes what the encoder writes" `Quick writer_matches_encoder
        ; test_case "grows and truncates" `Quick writer_buffer
        ; test_case "raw records" `Quick writer_raw
        ] )
    ; ( "prices"
      , [ test_case "round trip at the int64 edge" `Quick price_round_trip
        ; test_case
            "full int64 width from a decimal"
            `Quick
            price_of_bigdecimal_full_width
        ; test_case "rounding from a decimal" `Quick price_of_bigdecimal_rounds
        ; test_case "to float" `Quick price_to_float
        ] )
    ; ( "symbol mapping"
      , [ test_case "wire layout" `Quick symbol_mapping_layout
        ; test_case "record length ceiling" `Quick record_length_ceiling
        ] )
    ; ( "symbol map"
      , [ test_case "resolves from the stream" `Quick symbol_map_resolves
        ; test_case "scoped by publisher" `Quick symbol_map_publisher_scoped
        ; test_case "resolves at event time" `Quick symbol_map_event_time
        ; test_case "re-announcement is idempotent" `Quick symbol_map_reannounce
        ] )
    ]
;;

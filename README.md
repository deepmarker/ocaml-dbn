# dbn

Reading and writing [Databento DBN](https://databento.com/docs/standards-and-conventions/databento-binary-encoding)
records and metadata, in OCaml. DBN version 3.

The records are decoded from, and written to, a Jane Street
[`Iobuf`](https://github.com/janestreet/core_kernel) cursor, so a feed handler can
write straight into a network buffer and a reader never copies.

## What is in it

| | |
|---|---|
| `Dbn.Metadata` | the file or stream header: dataset, schema, time range, symbology |
| `Dbn.Record` | one record of any kind, read with `Record.of_iobuf` and written with `to_iobuf`: trades, MBO, MBP-1/10, BBO and CBBO, OHLCV, definitions, statistics, imbalance and status records, errors and symbol mappings |
| `Dbn.Price` | DBN's fixed-point price (the wire's decimal scaled by 1e9 in an `int64`), kept exact and converted to `float` or `Bigdecimal.t` only on demand |
| `Dbn.Writer` | a growing buffer of records, with `truncate` to abandon a half-written message and `reserve_raw` / `commit_raw` so a C reader can write records into it directly |
| `Dbn.Symbol_map` | a point-in-time symbol map in the manner of Databento's `PitSymbolMap`, keyed on `(publisher_id, instrument_id)` and keeping each mapping's validity interval, so a record resolves to the symbol it was published under |

`dbn-inspect` prints a (zstd-compressed or plain) `.dbn` file as S-expressions:

```sh
dbn-inspect -m trades.dbn.zst      # metadata only
dbn-inspect trades.dbn.zst         # every record
```

It does not do Databento's CSV or NDJSON conversion; for that use Databento's
own [`dbn`](https://github.com/databento/dbn) CLI. The executable has a different
name so as not to shadow it.

## Reading a file

```ocaml
let () =
  let buf = (* an Iobuf over the decompressed file *) ... in
  let (_ : Dbn.Metadata.t) = Dbn.Metadata.of_iobuf buf in
  (* the metadata block is padded to a multiple of 8 bytes *)
  while Iobuf.length buf > 0 do
    let record = Dbn.Record.of_iobuf buf in
    ...
  done
```

[`bin/main.ml`](bin/main.ml) is a complete reader, including the zstd step.

## Installing

```sh
opam pin add dbn git+https://github.com/deepmarker/ocaml-dbn
```

## Building and testing

```sh
dune build
dune test
```

The tests read Databento's own fixtures, one per schema, and round-trip them.

## License

ISC, see [LICENSE.md](LICENSE.md). The test fixtures in `test/data` are
Databento's, copied unchanged from [databento/dbn](https://github.com/databento/dbn)
under the Apache License 2.0 (see `test/data/LICENSE-databento-dbn`).

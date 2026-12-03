(lang dune 3.21)

(name dbn)

(generate_opam_files true)

(source
 (github deepmarker/ocaml-dbn))

(authors "Vincent Bernardoff <vbmithr@gmail.com>")

(maintainers "Vincent Bernardoff <vbmithr@gmail.com>")

(license ISC)

(documentation https://github.com/deepmarker/ocaml-dbn)

(package
 (name dbn)
 (synopsis "Databento DBN records: reading, writing and symbol maps")
 (description
  "Reads and writes Databento Binary Encoding (DBN) records and metadata (version 3): trades, MBO, MBP, BBO, OHLCV, definitions, statistics, imbalance and status records, exact fixed-point prices, a point-in-time symbol map, and dbn-inspect to print a DBN file.")
 (depends
  (ocaml
   (>= 4.14))
  dune
  core
  core_kernel
  core_unix
  bigdecimal
  ppx_jane
  zstandard
  (alcotest :with-test)))

open Core
open Dbn
open Zstandard

let zstd = Streaming.Decompression.create ()
let output = Bigstring.create (4096 * 4096)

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

let read_file fn =
  let content = In_channel.read_all fn in
  if Filename.check_suffix fn ".zst"
  then (
    let len = decompress (Bigstring.of_string content) output in
    Iobuf.of_bigstring ~len output)
  else Iobuf.of_string content
;;

let output_meta fn =
  let buf = read_file fn in
  let m = Metadata.of_iobuf buf in
  Format.printf "%a@." Sexp.pp_hum (Metadata.sexp_of_t m)
;;

let output_records fn =
  let buf = read_file fn in
  let (_ : Metadata.t) = Metadata.of_iobuf buf in
  let meta_len = Iobuf.length_lo buf in
  let padding =
    match meta_len mod 8 with
    | 0 -> 0
    | n -> 8 - n
  in
  Iobuf.advance buf padding;
  (* [limit] is the query limit, not a record count: read to the end. *)
  while Iobuf.length buf > 0 do
    let r = Record.of_iobuf buf in
    Format.printf "%a@." Sexp.pp_hum (Record.sexp_of_t r)
  done
;;

let cmd =
  Command.basic
    ~summary:"Inspect DBN metadata and records as S-expressions using the OCaml library"
    (let open Command.Let_syntax in
     [%map_open
       let meta = flag "m" no_arg ~doc:"Output metadata only"
       and fns = anon (non_empty_sequence_as_list ("dbn" %: string)) in
       fun () ->
         if meta
         then output_meta (List.hd_exn fns)
         else List.iter fns ~f:(fun fn -> output_records fn)])
;;

let () = Command_unix.run cmd

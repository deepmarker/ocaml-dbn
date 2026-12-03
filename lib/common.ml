open Core
open Iobuf

let padding = '\x00'
let sym_len = 71
let consume_ts buf = Consume.uint64_le_exn buf |> Time_ns.of_int_ns_since_epoch

let consume_ts_opt buf =
  let v = Consume.int64_t_le buf in
  (* Format.printf "ts_opt: got %Lx@." v; *)
  if Int64.(v = -1L)
  then None
  else Some (Time_ns.of_int63_ns_since_epoch (Int63.of_int64_exn v))
;;

let fill_ts buf ts = Time_ns.to_int_ns_since_epoch ts |> Fill.uint64_le_trunc buf

let fill_ts_opt buf = function
  | None -> Fill.int64_t_le buf (-1L)
  | Some ts -> fill_ts buf ts
;;

(* A price is the wire's int64 fixed point, kept as-is: see [Price]. Both
   directions are therefore a plain read or write, except that DBN's
   undefined-price sentinel becomes [None] where a field is optional. *)
let consume_price buf = Consume.int64_t_le buf |> Price.of_fixed

let consume_price_opt buf =
  let v = Consume.int64_t_le buf in
  if Int64.(v = Price.undef) then None else Some (Price.of_fixed v)
;;

let fill_price buf px = Fill.int64_t_le buf (Price.to_fixed px)

let fill_price_opt buf = function
  | None -> Fill.int64_t_le buf Price.undef
  | Some px -> Fill.int64_t_le buf (Price.to_fixed px)
;;

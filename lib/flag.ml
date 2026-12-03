open Core

type t =
  | F_LAST
  | F_TOB
  | F_SNAPSHOT
  | F_MBP
  | F_BAD_TS_RECV
  | F_MAYBE_BAD_BOOK
  | F_PUBLISHER_SPECIFIC
[@@deriving variants, sexp, equal]

let all_flags =
  [ F_LAST
  ; F_TOB
  ; F_SNAPSHOT
  ; F_MBP
  ; F_BAD_TS_RECV
  ; F_MAYBE_BAD_BOOK
  ; F_PUBLISHER_SPECIFIC
  ]
;;

let to_int = function
  | F_LAST -> 1 lsl 7
  | F_TOB -> 1 lsl 6
  | F_SNAPSHOT -> 1 lsl 5
  | F_MBP -> 1 lsl 4
  | F_BAD_TS_RECV -> 1 lsl 3
  | F_MAYBE_BAD_BOOK -> 1 lsl 2
  | F_PUBLISHER_SPECIFIC -> 1 lsl 1
;;

let of_int = function
  | 128 -> F_LAST
  | 64 -> F_TOB
  | 32 -> F_SNAPSHOT
  | 16 -> F_MBP
  | 8 -> F_BAD_TS_RECV
  | 4 -> F_MAYBE_BAD_BOOK
  | 2 -> F_PUBLISHER_SPECIFIC
  | _ -> failwith "Invalid flag"
;;

let of_int_opt i = Option.try_with (fun () -> of_int i)
(* write a function to parse a list of flags from an int (bitfield) *)

let of_int i =
  List.filter_map
    ~f:(fun flag -> if i land to_int flag <> 0 then Some flag else None)
    all_flags
;;

let to_int = List.fold_left ~init:0 ~f:(fun a x -> a lor to_int x)
let of_iobuf buf = Iobuf.Consume.uint8 buf |> of_int
let to_iobuf buf t = Iobuf.Fill.uint8_trunc buf (to_int t)

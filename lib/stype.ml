open Core

type t =
  | InstrumentId
  | RawSymbol
  | Smart
  | Continuous
  | Parent
  | NasdaqSymbol
  | CmsSymbol
  | Isin
  | UsCode
  | BbgCompId
  | BbgCompTicker
  | Figi
  | FigiTicker
  | ListingId
  | IssuerId
  | SecurityId
[@@deriving sexp, equal, variants]

let to_int = Variants.to_rank

let of_int i =
  let len = List.length Variants.descriptions in
  if i >= len then invalid_arg "invalid stype" else Obj.magic i
;;

let of_iobuf buf =
  let open Iobuf in
  Consume.uint8 buf |> of_int
;;

let to_iobuf buf t =
  let open Iobuf in
  Fill.uint8_trunc buf (to_int t)
;;

let of_iobuf_opt buf =
  let open Iobuf in
  match Consume.uint8 buf with
  | 255 -> None
  | v -> Some (of_int v)
;;

let to_iobuf_opt buf t =
  let open Iobuf in
  Fill.uint8_trunc
    buf
    (match t with
     | None -> 255
     | Some v -> to_int v)
;;

type t =
  | Add
  | Modify
  | Cancel
  | Clear
  | Trade
  | Fill
  | None
[@@deriving sexp, equal]

let of_char = function
  | 'A' -> Add
  | 'M' -> Modify
  | 'C' -> Cancel
  | 'R' -> Clear
  | 'T' -> Trade
  | 'F' -> Fill
  | 'N' -> None
  | _ -> failwith "Invalid action"
;;

let to_char = function
  | Add -> 'A'
  | Modify -> 'M'
  | Cancel -> 'C'
  | Clear -> 'R'
  | Trade -> 'T'
  | Fill -> 'F'
  | None -> 'N'
;;

let of_iobuf buf = Iobuf.Consume.char buf |> of_char
let to_iobuf buf t = Iobuf.Fill.char buf (to_char t)

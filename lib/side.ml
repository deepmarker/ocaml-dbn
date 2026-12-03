type t =
  | A
  | B
  | N
[@@deriving sexp, equal]

let of_char = function
  | 'A' -> A
  | 'B' -> B
  | 'N' -> N
  | _ -> failwith "Invalid side"
;;

let to_char = function
  | A -> 'A'
  | B -> 'B'
  | N -> 'N'
;;

let of_iobuf buf = Iobuf.Consume.char buf |> of_char
let to_iobuf buf t = Iobuf.Fill.char buf (to_char t)

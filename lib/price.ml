open Core

(* A DBN price is a decimal scaled by 1e9 into an int64, and that is what
   this is: the wire value, verbatim.

   Decoding used to widen it into a [Bigdecimal.t], which cost a GMP
   allocation plus a [canonicalize] -- a repeated-division loop stripping
   trailing zeros -- on every price of every record. Consumers then spent
   more work undoing it: a consumer scaled straight back to the very
   int64 the wire had carried for its depth column, and [Bigdecimal.to_float]
   for a float column goes via a decimal *string*, so each trade price was
   formatted by GMP and re-parsed. Profiling that consumer put ~5% of its
   cycles in converting prices to a representation nothing downstream wanted.

   Keeping the fixed point makes the wire round-trip exact, [to_int64] free
   and [to_float] a multiply. It also subsumes what the [Bigdecimal] was
   originally reached for: the top quarter of the int64 range, and
   [Int64.max_value] itself -- DBN's undefined-price sentinel -- do not fit
   OCaml's 63-bit [int] and used to raise mid-decode. Here they are just
   values. *)
type t = int64 [@@deriving compare, equal, hash]

let exponent = -9
let scale_float = 1e9

(* DBN's UNDEF_PRICE. [Common.consume_price_opt] maps it to [None]; it is
   exposed for the encoders that have to write it back out. *)
let undef = Int64.max_value
let zero = Int64.zero
let of_fixed t = t
let to_fixed t = t
let to_float t = Int64.to_float t /. scale_float
let of_float f = Int64.of_float (Float.round_nearest (f *. scale_float))

let to_bigdecimal t =
  Bigdecimal.of_bigint (Bigint.of_int64 t) |> Bigdecimal.scale_by ~power_of_ten:exponent
;;

let of_bigdecimal px =
  Bigdecimal.scale_by px ~power_of_ten:(-exponent)
  |> Bigdecimal.round_to_bigint
  |> Bigint.to_int64_exn
;;

(* Rendered as the decimal it denotes rather than as its scaled integer:
   a sexp of a record full of prices stays readable, and stays what it was
   when these fields were [Bigdecimal.t]. Neither direction is on a hot
   path -- decode and encode go through [of_fixed] / [to_fixed]. *)
let sexp_of_t t = Bigdecimal.sexp_of_t (to_bigdecimal t)
let t_of_sexp s = of_bigdecimal (Bigdecimal.t_of_sexp s)
let to_string t = Bigdecimal.to_string_no_sn (to_bigdecimal t)
let of_string s = of_bigdecimal (Bigdecimal.of_string s)
let pp ppf t = Format.pp_print_string ppf (to_string t)

include Comparable.Make (struct
    type nonrec t = t [@@deriving compare, sexp]
  end)

open Core

(* A consumer's view of a DBN stream's own symbology, built from the
   [SymbolMappingMsg] records the stream carries -- the analogue of the
   dbn crate's [PitSymbolMap] (rust/dbn/src/symbol_map.rs).

   Two deliberate differences from the crate.

   It keys on [(publisher_id, instrument_id)], not on the instrument ID
   alone. Some producers scope IDs to a dataset, so two venues can
   each hold ID 7; the crate gets away with the bare ID because one of
   its decoders reads one dataset, whereas a subscriber can be
   watching several streams at once.

   And it keeps the interval bounds the mapping records carry, so a
   record resolves at its own [ts_evt] rather than against whatever the
   symbol means now. That is what makes a rename legible: the records
   either side of one resolve to the symbol each was published under,
   which is the whole reason the registry is temporal. *)

module Key = struct
  module T = struct
    type t =
      { publisher_id : int
      ; instrument_id : int
      }
    [@@deriving sexp, compare, hash]
  end

  include T
  include Comparable.Make (T)
  include Hashable.Make (T)
end

module Interval = struct
  type t =
    { raw_symbol : string
    ; start : Time_ns.Alternate_sexp.t option
    ; stop : Time_ns.Alternate_sexp.t option
    }
  [@@deriving sexp, equal]

  (* Half-open, and an absent bound is the DBN open-ended sentinel
     rather than a missing value: [start = None] means "since forever",
     [stop = None] "until further notice". *)
  let covers t ts =
    Option.value_map t.start ~default:true ~f:(fun s -> Time_ns.( <= ) s ts)
    && Option.value_map t.stop ~default:true ~f:(fun e -> Time_ns.( < ) ts e)
  ;;
end

type t =
  { map : Interval.t list Key.Table.t
  ; mutable mappings : int
  }

let create () = { map = Key.Table.create (); mappings = 0 }
let length t = Hashtbl.length t.map
let is_empty t = Hashtbl.is_empty t.map
let mappings_seen t = t.mappings

(* An interval is identified by its start: one instrument cannot have
   two beginning at the same instant, and a re-sent record -- a live
   publisher re-announcing after a reconnect, or the same interval now
   carrying an end -- replaces the one it supersedes instead of piling
   up beside it. *)
let add_interval (i : Interval.t) is =
  let same, rest =
    List.partition_tf is ~f:(fun (j : Interval.t) ->
      Option.equal Time_ns.equal i.start j.start)
  in
  ignore (same : Interval.t list);
  i :: rest
  |> List.sort ~compare:(fun (a : Interval.t) b ->
    Option.compare Time_ns.compare b.start a.start)
;;

let on_symbol_mapping t ~publisher_id ~instrument_id (m : Symbolmapping.t) =
  (* The crate documents [sym_out] as always the [RawSymbol] side, and
     its [PitSymbolMap] reads the symbol from there; [sym_in] restates
     the ID the header already carries. *)
  let raw_symbol = Symbol.to_string m.sym_out in
  let key = { Key.publisher_id; instrument_id } in
  let i = { Interval.raw_symbol; start = m.start; stop = m.stop } in
  t.mappings <- succ t.mappings;
  Hashtbl.update t.map key ~f:(function
    | None -> [ i ]
    | Some is -> add_interval i is)
;;

let on_record t ({ h; p } : Record.t) =
  match p with
  | Record.Symbol_mapping m ->
    on_symbol_mapping t ~publisher_id:h.publisher_id ~instrument_id:h.instrument_id m;
    true
  | _ -> false
;;

let find t ~publisher_id ~instrument_id ~ts =
  Hashtbl.find t.map { Key.publisher_id; instrument_id }
  |> Option.bind ~f:(List.find ~f:(fun i -> Interval.covers i ts))
  |> Option.map ~f:(fun (i : Interval.t) -> i.raw_symbol)
;;

(* What a record's header resolves to. [None] is the mapping-before-data
   invariant being violated -- the producer sent data for an instrument
   it never announced, or announced for an interval this event falls
   outside -- and is the consumer's cue to quarantine, not to invent a
   name for it. *)
let resolve t ({ h; _ } : Record.t) =
  find t ~publisher_id:h.publisher_id ~instrument_id:h.instrument_id ~ts:h.ts_evt
;;

let to_alist t =
  Hashtbl.to_alist t.map
  |> List.map ~f:(fun (k, is) -> k, List.rev is)
  |> List.sort ~compare:(fun (a, _) (b, _) -> Key.compare a b)
;;

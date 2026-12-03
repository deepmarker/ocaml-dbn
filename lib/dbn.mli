open Core

(** A DBN price: the wire's decimal scaled by 1e9 into an int64, kept in
    that fixed point rather than widened into a [Bigdecimal.t]. [to_fixed]
    is the wire value itself, [to_float] a multiply; [to_bigdecimal] is
    there for the callers that genuinely need exact decimal arithmetic and
    is the only conversion that costs anything. *)
module Price : sig
  type t [@@deriving sexp, compare, equal, hash]

  include Comparable.S with type t := t

  val zero : t

  (** DBN's UNDEF_PRICE, i.e. what an absent optional price encodes to. *)
  val undef : int64

  val of_fixed : int64 -> t
  val to_fixed : t -> int64
  val of_float : float -> t
  val to_float : t -> float
  val of_bigdecimal : Bigdecimal.t -> t
  val to_bigdecimal : t -> Bigdecimal.t
  val of_string : string -> t
  val to_string : t -> string
  val pp : Format.formatter -> t -> unit
end

module Symbol : sig
  type t =
    | Raw of string
    | ID of int
    | Other of Stype.t * string
  [@@deriving sexp, equal]
end

module Stype : sig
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
end

module Schema : module type of Schema

module Metadata : sig
  module Mapping : sig
    type t =
      { start : Date.t
      ; stop : Date.t
      ; sym : Symbol.t
      }
  end

  module Symbols : sig
    type t =
      { resolved : string list
      ; partial : string list
      ; not_found : string list
      ; mappings : (string * Mapping.t list) list
      }
  end

  type t =
    { version : int
    ; dataset : string
    ; schema : Schema.t option
    ; start : Time_ns.t
    ; stop : Time_ns.t option
    ; limit : int
    ; stype_in : Stype.t option
    ; stype_out : Stype.t
    ; ts_out : bool
    ; sym_len : int
    ; sch_def : string
    ; symbols : Symbols.t
    }
  [@@deriving equal, sexp]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module RType : sig
  type t =
    | MBP_0 (** Also used for trades. *)
    | MBP_1
    | MBP_10
    | OHLCV_deprecated
    | Status
    | Definition
    | Imbalance
    | Error (** Live *)
    | Symbol_mapping (** Live *)
    | System (** Live *)
    | Statistics
    | OHLCV_1s
    | OHLCV_1m
    | OHLCV_1h
    | OHLCV_1d
    | OHLCV_eod
    | MBO
    | CMBP_1
    | CBBO_1s
    | CBBO_1m
    | TCBBO
    | BBO_1s
    | BBO_1m
  [@@deriving equal, sexp]
end

module Header : sig
  type t =
    { rtype : RType.t
    ; publisher_id : int
    ; instrument_id : int
    ; ts_evt : Time_ns.Alternate_sexp.t
      (** For market data, this represents the time that the event is
          received by the matching engine (tag 60 in FIX encoding). *)
    }
  [@@deriving equal, sexp, fields]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> int * t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module Side : sig
  type t =
    | A
    | B
    | N
  [@@deriving sexp, equal]
end

module Action : sig
  type t =
    | Add
    | Modify
    | Cancel
    | Clear
    | Trade
    | Fill
    | None
  [@@deriving sexp, equal]
end

module Flag : sig
  type t =
    | F_LAST
    | F_TOB
    | F_SNAPSHOT
    | F_MBP
    | F_BAD_TS_RECV
    | F_MAYBE_BAD_BOOK
    | F_PUBLISHER_SPECIFIC
  [@@deriving variants, sexp, equal]
end

module Bapair : sig
  (** A price level.  Unfilled levels carry [None] prices. *)
  type t =
    { bid_px : Price.t option
    ; ask_px : Price.t option
    ; bid_sz : int
    ; ask_sz : int
    ; bid_ct : int
    ; ask_ct : int
    }
  [@@deriving sexp, equal]

  val empty : t
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module Cbapair : sig
  (** A price level consolidated from multiple venues: the order counts
      of {!Bapair} are replaced by the publisher IDs of the venues
      holding the best bid and ask. *)
  type t =
    { bid_px : Price.t option
    ; ask_px : Price.t option
    ; bid_sz : int
    ; ask_sz : int
    ; bid_pb : int
    ; ask_pb : int
    }
  [@@deriving sexp, equal]

  val empty : t
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module Bbo : sig
  type t =
    { px : Price.t
    ; sz : int
    ; side : Side.t
    ; flags : Flag.t list
    ; ts_recv : Time_ns.Alternate_sexp.t
    ; seq : int
    ; pair : Bapair.t
    }
  [@@deriving sexp, equal]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module Stattype : sig
  type t =
    | OpeningPrice (** The price of the first trade of an instrument. *)
    | IndicativeOpeningPrice
    (** The probable price of the first trade of an instrument
        published during pre-open. *)
    | SettlementPrice (** The settlement price of an instrument. *)
    | TradingSessionLowPrice
    (** The lowest trade price of an instrument during the trading session. *)
    | TradingSessionHighPrice
    (** The highest trade price of an instrument during the trading session. *)
    | ClearedVolume
    (** The number of contracts cleared for an instrument on the
        previous trading date. *)
    | LowestOffer
    | HighestBid
    | OpenInterest
    | FixingPrice (** The volume-weighted average price (VWAP) for a fixing period. *)
    | ClosePrice
    | NetChange
    (** The change in price from the close price of the previous trading session to the most recent trading session. *)
    | Vwap (** The volume-weighted average price (VWAP) during the trading session. *)
    | Volatility (** The implied volatility associated with the settlement price. *)
    | Delta (** The option delta associated with the settlement price. *)
    | UncrossingPrice
    | UpperPriceLimit (** The exchange defined upper price limit. *)
    | LowerPriceLimit (** The exchange defined lower price limit. *)
    | BlockVolume
    (** The number of Block contracts cleared for an instrument on the
        previous trading date. *)
    | VenueSpecificVolume1
    (** A venue specific volume statistic. Refer to the venue
        documentation for more information. *)
    (* DM extensions *)
    | FundingRate8h
    | IndicativeFundingRate8h
    | FundingPremium8h (** rate * spot price *)
    | FundingIndex
    | ClearedQuoteVolume
    | NumTrades (** Total number of trades. *)
    | NetChangePct
    (** The percent change in price from the close price of the
        previous trading session to the most recent trading
        session. *)
    | MarkPrice
    | IndexPrice
  [@@deriving sexp, compare, equal, variants]

  include Comparable.S with type t := t
end

module Statistics : sig
  type t =
    { ts_recv : Time_ns.Alternate_sexp.t
    ; ts_ref : Time_ns.Alternate_sexp.t option
    ; price : Price.t option
    ; quantity : int option
    ; sequence : int
    ; ts_in_delta : Time_ns.Span.t
    ; typ : Stattype.t
    ; channel_id : int
    ; update_action : [ `New | `Delete ]
    ; flags : int
    }
  [@@deriving sexp, equal]

  val create
    :  ?ts_ref:Time_ns.t
    -> ?price:Price.t
    -> ?quantity:int
    -> ?sequence:int
    -> ?channel_id:int
    -> ?update_action:[ `Delete | `New ]
    -> ?flags:int
    -> ?ts_in_delta:Time_ns.Span.t
    -> Stattype.t
    -> Time_ns.t
    -> t

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit

  type _ typ

  val px : Price.t typ
  val qty : int typ
  val get : 'a typ -> t -> 'a
end

module Trade : sig
  type t =
    { px : Price.t
    ; sz : int
    ; action : Action.t
    ; side : Side.t
    ; flags : Flag.t list
    ; depth : int
    ; ts_recv : Time_ns.Alternate_sexp.t
    ; ts_in_delta : Time_ns.Span.t (* diff between ts_recv *)
    ; seq : int
    }
  [@@deriving sexp, equal]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module Mbo : sig
  (** Market-by-order. A price-aggregated venue has no order behind a
      row, so [order_id] is free for the producer to use — a venue whose
      depth message covers a *range* of update ids can put the first of
      that range here and the last in [sequence], which is what gap
      detection downstream needs. Both ends are required because ids are
      not dense across messages: [sequence] alone cannot distinguish a
      coalesced range from a lost message. *)
  type t =
    { order_id : int64
    ; price : Price.t
    ; sz : int
    ; flags : Flag.t list
    ; channel_id : int
    ; action : Action.t
    ; side : Side.t
    ; ts_recv : Time_ns.Alternate_sexp.t
    ; ts_in_delta : int
    ; sequence : int
    }
  [@@deriving sexp, equal]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module Cbbo : sig
  (** Consolidated BBO: the [cbbo-1s], [cbbo-1m] and [tcbbo] schemas. *)
  type t =
    { px : Price.t option
    ; sz : int
    ; side : Side.t
    ; flags : Flag.t list
    ; ts_recv : Time_ns.Alternate_sexp.t
    ; levels : Cbapair.t list
    }
  [@@deriving sexp, equal]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module Mbp : sig
  (** Market-by-price.  The fixed part is shared by the [mbp-1]/[tbbo]
      schemas (one level) and [mbp-10] (ten levels); they differ only in
      the length of [levels]. *)
  type t =
    { px : Price.t option
    ; sz : int
    ; action : Action.t
    ; side : Side.t
    ; flags : Flag.t list
    ; depth : int
    ; ts_recv : Time_ns.Alternate_sexp.t
    ; ts_in_delta : Time_ns.Span.t
    ; seq : int
    ; levels : Bapair.t list
    }
  [@@deriving sexp, equal]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : num_levels:int -> ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module Cmbp : sig
  (** Consolidated market-by-price with a book depth of 1: the [cmbp-1]
      schema.  Note it carries neither [depth] nor [seq]. *)
  type t =
    { px : Price.t option
    ; sz : int
    ; action : Action.t
    ; side : Side.t
    ; flags : Flag.t list
    ; ts_recv : Time_ns.Alternate_sexp.t
    ; ts_in_delta : Time_ns.Span.t
    ; levels : Cbapair.t list
    }
  [@@deriving sexp, equal]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module Ohlcv : sig
  (** Open, high, low, close and volume, for all the [ohlcv-*] schemas.
      The cadence is carried by the record header's {!RType.t}. *)
  type t =
    { open_ : Price.t option
    ; high : Price.t option
    ; low : Price.t option
    ; close : Price.t option
    ; volume : int
    }
  [@@deriving sexp, equal]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

(** Trading status.  [Status.Tri_state.t] is [None] for the wire's
    "not available". *)
module Status : module type of Status

module Imbalance : module type of Imbalance

module Symbolmapping : sig
  type t =
    { sym_in : Symbol.t
    ; sym_out : Symbol.t
    ; start : Time_ns.Alternate_sexp.t option
    ; stop : Time_ns.Alternate_sexp.t option
    }
  [@@deriving sexp, equal]

  val pp : Format.formatter -> t -> unit

  (** [len] defaults to the v2/v3 symbol width of 71. *)
  val of_iobuf : ?len:int -> ([> read ], Iobuf.seek) Iobuf.t -> t

  val to_iobuf : ?len:int -> (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

module InstrumentClass : module type of Instrumentclass
module MatchingAlgo : module type of Matchingalgo

(* Too long to repeat here... *)
module Instrument : module type of Instrument

module CtrlMsg : sig
  type kind =
    | System
    | Error
  [@@deriving sexp, equal]

  type t =
    { msg : string
    ; code : int
    ; is_last : bool
    }
  [@@deriving sexp, equal]

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> kind -> t
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> kind -> unit
end

module Record : sig
  type payload =
    | Mbo of Mbo.t
    | Trade of Trade.t
    | Mbp1 of Mbp.t
    | Mbp10 of Mbp.t
    | BBO of Bbo.t
    | Cmbp1 of Cmbp.t
    | Cbbo of Cbbo.t
    | Ohlcv of Ohlcv.t
    | Status of Status.t
    | Imbalance of Imbalance.t
    | Statistics of Statistics.t
    | Instrument of Instrument.t
    | Error of CtrlMsg.t
    | System of CtrlMsg.t
    | Symbol_mapping of Symbolmapping.t
  [@@deriving sexp, equal, variants]

  type t =
    { h : Header.t
    ; p : payload
    }
  [@@deriving sexp, equal]

  val statistics
    :  publisher_id:int
    -> instrument_id:int
    -> ts_evt:Time_ns.t
    -> Statistics.t
    -> t

  (** One book update, as market-by-price data in the market-by-order
      record: MBO carries no fixed level array, so full depth survives
      where an [Mbp10] row would truncate it to ten, and the venue's own
      action is kept rather than re-derived from a snapshot diff.

      The payload's flags carry the structure a consumer needs:
      [F_MBP] that the row is price-aggregated (no order behind it),
      [F_LAST] that it is the final row of one venue message — and so
      where an atomic update ends — and [F_SNAPSHOT] that it belongs to
      a snapshot rather than a delta. *)
  val mbo : publisher_id:int -> instrument_id:int -> ts_evt:Time_ns.t -> Mbo.t -> t

  (** An execution, as the trades schema encodes it: rtype [MBP_0]
      with a [Trade.t] payload. *)
  val trade : publisher_id:int -> instrument_id:int -> ts_evt:Time_ns.t -> Trade.t -> t

  (** One top-of-book event, as the [mbp-1] schema encodes it: rtype
      [MBP_1], and in [levels] exactly one pair, the top of the book after
      the event. Not the [bbo-1s]/[bbo-1m] schemas, which sample an
      interval and whose price and size are the last trade's. Raises
      [Invalid_argument] on any other level count, which the wire could
      not delimit. *)
  val mbp1 : publisher_id:int -> instrument_id:int -> ts_evt:Time_ns.t -> Mbp.t -> t

  (** Databento-compatible [SymbolMappingMsg]: the registry
      [instrument_id] in the header (where [dbn]'s [PitSymbolMap] reads
      it) and [raw_symbol] as the [RawSymbol]-typed [sym_out]. [start]
      and [stop] are the registry validity interval, [None] encoding the
      open-ended [UNDEF_TIMESTAMP] sentinel. [ts_evt] is the
      announcement time, which must stay monotonic with the market
      records that follow it on the same publication. *)
  val symbol_mapping
    :  publisher_id:int
    -> instrument_id:int
    -> ts_evt:Time_ns.t
    -> raw_symbol:string
    -> start:Time_ns.t option
    -> stop:Time_ns.t option
    -> t

  (** A record header stores its length as a u8 counting 4-byte units,
      so this is the format's own ceiling on one record. *)
  val max_bytes : int

  val pp : Format.formatter -> t -> unit
  val of_iobuf : ([> read ], Iobuf.seek) Iobuf.t -> t

  (** Raises if the encoded record exceeds {!max_bytes}: the length
      field would wrap, and the truncated length is plausible enough
      that a decoder carries on and misparses everything after it. *)
  val to_iobuf : (read_write, Iobuf.seek) Iobuf.t -> t -> unit
end

(** Records written straight into a growable byte buffer, from their fields.

    For a producer on a hot path: building a {!Record.t} per book level
    only for {!Record.to_iobuf} to take it apart again costs a header, a
    payload, a variant, a boxed price and a flag list per row. [mbo],
    [trade] and [mbp1] write exactly the bytes {!Record.to_iobuf} writes for
    the corresponding record; {!record} takes any other record through that
    encoder into the same buffer.

    [price]s are the wire's int64 fixed point ({!Price.to_fixed}), with
    {!Price.undef} for an absent one. [ts_in_delta] is nanoseconds. Fields
    wider than the wire keep their low bytes, as the encoder's do. *)
module Writer : sig
  type t

  (** [capacity] is a starting size; the buffer grows as records need. *)
  val create : ?capacity:int -> unit -> t

  (** The bytes written are [\[0, length)]. The buffer is replaced when it
      grows, so take it after writing, not before. *)
  val buffer : t -> Bigstring.t

  val length : t -> int
  val records : t -> int
  val reset : t -> unit

  (** Back to an earlier [length] and [records] count, so a producer can
      abandon a message part way without leaving half of it behind. *)
  val truncate : t -> length:int -> records:int -> unit

  (** For records made by something else, straight into the buffer: a C reader
      that writes a venue's frame as records. [reserve_raw t n] makes room for
      [n] bytes and answers the buffer and the position they go at; take the
      buffer from here, as it may have been replaced. [commit_raw t ~bytes] then
      accounts for the [bytes] written there, which must be a whole number of
      records: each is counted by the length its first byte gives, and a
      [bytes] that does not end on a record boundary raises. *)
  val reserve_raw : t -> int -> Bigstring.t * int

  val commit_raw : t -> bytes:int -> unit

  val mbo
    :  t
    -> publisher_id:int
    -> instrument_id:int
    -> ts_evt:Time_ns.t
    -> order_id:int64
    -> price:int64
    -> sz:int
    -> flags:Flag.t list
    -> channel_id:int
    -> action:Action.t
    -> side:Side.t
    -> ts_recv:Time_ns.t
    -> ts_in_delta:int
    -> sequence:int
    -> unit

  (** The trades schema: rtype [MBP_0]. *)
  val trade
    :  t
    -> publisher_id:int
    -> instrument_id:int
    -> ts_evt:Time_ns.t
    -> price:int64
    -> sz:int
    -> action:Action.t
    -> side:Side.t
    -> flags:Flag.t list
    -> depth:int
    -> ts_recv:Time_ns.t
    -> ts_in_delta:int
    -> sequence:int
    -> unit

  (** [MBP_1], with its one level. *)
  val mbp1
    :  t
    -> publisher_id:int
    -> instrument_id:int
    -> ts_evt:Time_ns.t
    -> price:int64
    -> sz:int
    -> action:Action.t
    -> side:Side.t
    -> flags:Flag.t list
    -> depth:int
    -> ts_recv:Time_ns.t
    -> ts_in_delta:int
    -> sequence:int
    -> bid_px:int64
    -> ask_px:int64
    -> bid_sz:int
    -> ask_sz:int
    -> bid_ct:int
    -> ask_ct:int
    -> unit

  val record : t -> Record.t -> unit

  (** The records in [\[pos, pos + len)] (by default everything written),
      read back with {!Record.of_iobuf}. *)
  val to_records : ?pos:int -> ?len:int -> t -> Record.t list
end

(** A consumer's view of a stream's own symbology, built from the
    [SymbolMappingMsg] records the stream carries: the analogue of the
    dbn crate's [PitSymbolMap]. A consumer holding one does not need IH
    to interpret a record -- the stream is self-describing. *)
module Symbol_map : sig
  module Key : sig
    type t =
      { publisher_id : int
      ; instrument_id : int
      }
    [@@deriving sexp, compare, hash]

    include Comparable.S with type t := t
  end

  module Interval : sig
    type t =
      { raw_symbol : string
      ; start : Time_ns.Alternate_sexp.t option
      ; stop : Time_ns.Alternate_sexp.t option
      }
    [@@deriving sexp, equal]
  end

  type t

  val create : unit -> t

  (** Absorb a record. [true] if it was a mapping and updated the map,
      [false] for anything else -- so a caller can drive its whole
      stream through this without matching first. *)
  val on_record : t -> Record.t -> bool

  (** [find t ~publisher_id ~instrument_id ~ts] is the raw symbol that
      identity had at [ts].

      Keyed on the publisher as well as the instrument, because some
      producers scope IDs to a dataset: two venues can each hold ID 7, and a
      subscriber may be watching both streams. Resolved at [ts] rather
      than at the present, so the records either side of a rename each
      resolve to the symbol they were published under. *)
  val find : t -> publisher_id:int -> instrument_id:int -> ts:Time_ns.t -> string option

  (** {!find} on a record's own header.

      [None] means the mapping-before-data invariant was violated: the
      producer sent data for an instrument it never announced, or
      announced for an interval this event falls outside. Quarantine it
      -- do not invent a name. *)
  val resolve : t -> Record.t -> string option

  val length : t -> int
  val is_empty : t -> bool

  (** Mapping records absorbed, re-announcements included. *)
  val mappings_seen : t -> int

  (** Every identity known, with its intervals oldest first. *)
  val to_alist : t -> (Key.t * Interval.t list) list
end

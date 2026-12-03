open Core

module T = struct
  type t =
    | OpeningPrice
    | IndicativeOpeningPrice
    | SettlementPrice
    | TradingSessionLowPrice
    | TradingSessionHighPrice
    | ClearedVolume
    | LowestOffer
    | HighestBid
    | OpenInterest
    | FixingPrice
    | ClosePrice
    | NetChange
    | Vwap
    | Volatility
    | Delta
    | UncrossingPrice
    | UpperPriceLimit
    | LowerPriceLimit
    | BlockVolume
    | VenueSpecificVolume1
    (* DM extensions *)
    | FundingRate8h
    | IndicativeFundingRate8h
    | FundingPremium8h
    | FundingIndex
    | ClearedQuoteVolume
    | NumTrades
    | NetChangePct
    | MarkPrice
    | IndexPrice
  [@@deriving sexp, compare, equal, variants]
end

include T

let to_int = function
  | OpeningPrice -> 1
  | IndicativeOpeningPrice -> 2
  | SettlementPrice -> 3
  | TradingSessionLowPrice -> 4
  | TradingSessionHighPrice -> 5
  | ClearedVolume -> 6
  | LowestOffer -> 7
  | HighestBid -> 8
  | OpenInterest -> 9
  | FixingPrice -> 10
  | ClosePrice -> 11
  | NetChange -> 12
  | Vwap -> 13
  | Volatility -> 14
  | Delta -> 15
  | UncrossingPrice -> 16
  | UpperPriceLimit -> 17
  | LowerPriceLimit -> 18
  | BlockVolume -> 19
  | VenueSpecificVolume1 -> 10001
  | FundingRate8h -> 20000
  | IndicativeFundingRate8h -> 20001
  | FundingPremium8h -> 20002
  | FundingIndex -> 20003
  | ClearedQuoteVolume -> 20004
  | NumTrades -> 20005
  | NetChangePct -> 20006
  | MarkPrice -> 20007
  | IndexPrice -> 20008
;;

let of_int = function
  | 1 -> OpeningPrice
  | 2 -> IndicativeOpeningPrice
  | 3 -> SettlementPrice
  | 4 -> TradingSessionLowPrice
  | 5 -> TradingSessionHighPrice
  | 6 -> ClearedVolume
  | 7 -> LowestOffer
  | 8 -> HighestBid
  | 9 -> OpenInterest
  | 10 -> FixingPrice
  | 11 -> ClosePrice
  | 12 -> NetChange
  | 13 -> Vwap
  | 14 -> Volatility
  | 15 -> Delta
  | 16 -> UncrossingPrice
  | 17 -> UpperPriceLimit
  | 18 -> LowerPriceLimit
  | 19 -> BlockVolume
  | 10001 -> VenueSpecificVolume1
  | 20000 -> FundingRate8h
  | 20001 -> IndicativeFundingRate8h
  | 20002 -> FundingPremium8h
  | 20003 -> FundingIndex
  | 20004 -> ClearedQuoteVolume
  | 20005 -> NumTrades
  | 20006 -> NetChangePct
  | 20007 -> MarkPrice
  | 20008 -> IndexPrice
  | v -> raise_s [%message "StatType.of_int" ~(v : int)]
;;

let of_iobuf buf = of_int (Iobuf.Consume.uint16_le buf)
let to_iobuf buf t = Iobuf.Fill.uint16_le_trunc buf (to_int t)

include Comparable.Make (T)

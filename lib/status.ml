open Core

module Action = struct
  type t =
    | None
    | PreOpen
    | PreCross
    | Quoting
    | Cross
    | Rotation
    | NewPriceIndication
    | Trading
    | Halt
    | Pause
    | Suspend
    | PreClose
    | Close
    | PostClose
    | SsrChange
    | NotAvailableForTrading
  [@@deriving sexp, equal, variants]

  let to_int = Variants.to_rank

  let of_int i =
    if i < 0 || i >= List.length Variants.descriptions
    then raise_s [%message "Status.Action.of_int: invalid" ~(i : int)]
    else Obj.magic i
  ;;

  let of_iobuf buf = Iobuf.Consume.uint16_le buf |> of_int
  let to_iobuf buf t = Iobuf.Fill.uint16_le_trunc buf (to_int t)
end

module Reason = struct
  type t =
    | None
    | Scheduled
    | SurveillanceIntervention
    | MarketEvent
    | InstrumentActivation
    | InstrumentExpiration
    | RecoveryInProcess
    | Regulatory
    | Administrative
    | NonCompliance
    | FilingsNotCurrent
    | SecTradingSuspension
    | NewIssue
    | IssueAvailable
    | IssuesReviewed
    | FilingReqsSatisfied
    | NewsPending
    | NewsReleased
    | NewsAndResumptionTimes
    | NewsNotForthcoming
    | OrderImbalance
    | LuldPause
    | Operational
    | AdditionalInformationRequested
    | MergerEffective
    | Etf
    | CorporateAction
    | NewSecurityOffering
    | MarketWideHaltLevel1
    | MarketWideHaltLevel2
    | MarketWideHaltLevel3
    | MarketWideHaltCarryover
    | MarketWideHaltResumption
    | QuotationNotAvailable
  [@@deriving sexp, equal, variants]

  let to_int = function
    | None -> 0
    | Scheduled -> 1
    | SurveillanceIntervention -> 2
    | MarketEvent -> 3
    | InstrumentActivation -> 4
    | InstrumentExpiration -> 5
    | RecoveryInProcess -> 6
    | Regulatory -> 10
    | Administrative -> 11
    | NonCompliance -> 12
    | FilingsNotCurrent -> 13
    | SecTradingSuspension -> 14
    | NewIssue -> 15
    | IssueAvailable -> 16
    | IssuesReviewed -> 17
    | FilingReqsSatisfied -> 18
    | NewsPending -> 30
    | NewsReleased -> 31
    | NewsAndResumptionTimes -> 32
    | NewsNotForthcoming -> 33
    | OrderImbalance -> 40
    | LuldPause -> 50
    | Operational -> 60
    | AdditionalInformationRequested -> 70
    | MergerEffective -> 80
    | Etf -> 90
    | CorporateAction -> 100
    | NewSecurityOffering -> 110
    | MarketWideHaltLevel1 -> 120
    | MarketWideHaltLevel2 -> 121
    | MarketWideHaltLevel3 -> 122
    | MarketWideHaltCarryover -> 123
    | MarketWideHaltResumption -> 124
    | QuotationNotAvailable -> 130
  ;;

  let of_int = function
    | 0 -> None
    | 1 -> Scheduled
    | 2 -> SurveillanceIntervention
    | 3 -> MarketEvent
    | 4 -> InstrumentActivation
    | 5 -> InstrumentExpiration
    | 6 -> RecoveryInProcess
    | 10 -> Regulatory
    | 11 -> Administrative
    | 12 -> NonCompliance
    | 13 -> FilingsNotCurrent
    | 14 -> SecTradingSuspension
    | 15 -> NewIssue
    | 16 -> IssueAvailable
    | 17 -> IssuesReviewed
    | 18 -> FilingReqsSatisfied
    | 30 -> NewsPending
    | 31 -> NewsReleased
    | 32 -> NewsAndResumptionTimes
    | 33 -> NewsNotForthcoming
    | 40 -> OrderImbalance
    | 50 -> LuldPause
    | 60 -> Operational
    | 70 -> AdditionalInformationRequested
    | 80 -> MergerEffective
    | 90 -> Etf
    | 100 -> CorporateAction
    | 110 -> NewSecurityOffering
    | 120 -> MarketWideHaltLevel1
    | 121 -> MarketWideHaltLevel2
    | 122 -> MarketWideHaltLevel3
    | 123 -> MarketWideHaltCarryover
    | 124 -> MarketWideHaltResumption
    | 130 -> QuotationNotAvailable
    | i -> raise_s [%message "Status.Reason.of_int: invalid" ~(i : int)]
  ;;

  let of_iobuf buf = Iobuf.Consume.uint16_le buf |> of_int
  let to_iobuf buf t = Iobuf.Fill.uint16_le_trunc buf (to_int t)
end

module Trading_event = struct
  type t =
    | None
    | NoCancel
    | ChangeTradingSession
    | ImpliedMatchingOn
    | ImpliedMatchingOff
  [@@deriving sexp, equal, variants]

  let to_int = Variants.to_rank

  let of_int i =
    if i < 0 || i >= List.length Variants.descriptions
    then raise_s [%message "Status.Trading_event.of_int: invalid" ~(i : int)]
    else Obj.magic i
  ;;

  let of_iobuf buf = Iobuf.Consume.uint16_le buf |> of_int
  let to_iobuf buf t = Iobuf.Fill.uint16_le_trunc buf (to_int t)
end

(* [None] is the wire's "not available" ('~'). *)
module Tri_state = struct
  type t = bool option [@@deriving sexp, equal]

  let of_char = function
    | '~' -> None
    | 'N' -> Some false
    | 'Y' -> Some true
    | c -> raise_s [%message "Status.Tri_state.of_char: invalid" ~(c : char)]
  ;;

  let to_char = function
    | None -> '~'
    | Some false -> 'N'
    | Some true -> 'Y'
  ;;

  let of_iobuf buf = Iobuf.Consume.char buf |> of_char
  let to_iobuf buf t = Iobuf.Fill.char buf (to_char t)
end

type t =
  { ts_recv : Time_ns.Alternate_sexp.t
  ; action : Action.t
  ; reason : Reason.t
  ; trading_event : Trading_event.t
  ; is_trading : Tri_state.t
  ; is_quoting : Tri_state.t
  ; is_short_sell_restricted : Tri_state.t
  }
[@@deriving sexp, equal]

let pp ppf t = Sexp.pp ppf (sexp_of_t t)

let of_iobuf buf =
  let open Iobuf in
  let ts_recv = Common.consume_ts buf in
  let action = Action.of_iobuf buf in
  let reason = Reason.of_iobuf buf in
  let trading_event = Trading_event.of_iobuf buf in
  let is_trading = Tri_state.of_iobuf buf in
  let is_quoting = Tri_state.of_iobuf buf in
  let is_short_sell_restricted = Tri_state.of_iobuf buf in
  advance buf 7;
  { ts_recv
  ; action
  ; reason
  ; trading_event
  ; is_trading
  ; is_quoting
  ; is_short_sell_restricted
  }
;;

let to_iobuf buf t =
  let open Iobuf in
  Common.fill_ts buf t.ts_recv;
  Action.to_iobuf buf t.action;
  Reason.to_iobuf buf t.reason;
  Trading_event.to_iobuf buf t.trading_event;
  Tri_state.to_iobuf buf t.is_trading;
  Tri_state.to_iobuf buf t.is_quoting;
  Tri_state.to_iobuf buf t.is_short_sell_restricted;
  Fill.tail_padded_fixed_string ~padding:Common.padding ~len:7 buf ""
;;

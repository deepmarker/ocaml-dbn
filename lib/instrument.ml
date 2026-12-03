open Core
open Common
module InstrumentClass = Instrumentclass
module MatchingAlgo = Matchingalgo

type t =
  { ts_recv : Time_ns.Alternate_sexp.t
  ; min_price_increment : Price.t option
  ; display_factor : Price.t
  ; expiration : Time_ns.Alternate_sexp.t option
  ; activation : Time_ns.Alternate_sexp.t option
  ; high_limit_price : Price.t option
  ; low_limit_price : Price.t option
  ; max_price_variation : Price.t option
  ; unit_of_measure_qty : Price.t option
  ; min_price_increment_amount : Price.t option
  ; price_ratio : Price.t option
  ; strike_price : Price.t option
  ; raw_instrument_id : int
  ; leg_price : Price.t option
  ; leg_delta : Price.t option
  ; inst_attrib_value : int
  ; underlying_id : int
  ; market_depth_implied : int
  ; market_depth : int
  ; market_segment_id : int
  ; max_trade_vol : int
  ; min_lot_size : int
  ; min_lot_size_block : int
  ; min_lot_size_round_lot : int
  ; min_trade_vol : int
  ; contract_multiplier : int
  ; decay_quantity : int
  ; original_contract_size : int
  ; leg_instrument_id : int
  ; leg_ratio_price_numerator : int
  ; leg_ratio_price_denominator : int
  ; leg_ratio_qty_numerator : int
  ; leg_ratio_qty_denominator : int
  ; leg_underlying_id : int
  ; appl_id : int
  ; maturity_year : int
  ; decay_start_date : int
  ; channel_id : int
  ; leg_count : int
  ; leg_index : int
  ; currency : string (* [c_char; 4] *)
  ; settl_currency : string (* [c_char; 4] *)
  ; secsubtype : string (* [c_char; 6] *)
  ; raw_symbol : string (* [c_char; SYMBOL_CSTR_LEN] *)
  ; group : string (* [c_char; 21] *)
  ; exchange : string (* [c_char; 5] *)
  ; asset : string (* [c_char; ASSET_CSTR_LEN] *)
  ; cfi : string (* [c_char; 7] *)
  ; security_type : string (* [c_char; 7] *)
  ; unit_of_measure : string (* [c_char; 31] *)
  ; underlying : string (* [c_char; 21] *)
  ; strike_price_currency : string (* [c_char; 4] *)
  ; leg_raw_symbol : string (* [c_char; SYMBOL_CSTR_LEN] *)
  ; instrument_class : InstrumentClass.t (* c_char *)
  ; match_algorithm : MatchingAlgo.t (* c_char *)
  ; main_fraction : int
  ; price_display_format : int
  ; sub_fraction : int
  ; underlying_product : int
  ; security_update_action : [ `Add | `Modify | `Delete | `Invalid ] (* c_char *)
  ; maturity_month : int
  ; maturity_day : int
  ; maturity_week : int
  ; user_defined_instrument : bool (* c_char *)
  ; contract_multiplier_unit : int
  ; flow_schedule_type : int
  ; tick_rule : int
  ; leg_instrument_class : char (* c_char *)
  ; leg_side : char (* c_char *)
  }
[@@deriving sexp, equal]

let to_iobuf buf t =
  let open Iobuf in
  fill_ts buf t.ts_recv;
  fill_price_opt buf t.min_price_increment;
  fill_price buf t.display_factor;
  fill_ts_opt buf t.expiration;
  fill_ts_opt buf t.activation;
  fill_price_opt buf t.high_limit_price;
  fill_price_opt buf t.low_limit_price;
  fill_price_opt buf t.max_price_variation;
  fill_price_opt buf t.unit_of_measure_qty;
  fill_price_opt buf t.min_price_increment_amount;
  fill_price_opt buf t.price_ratio;
  fill_price_opt buf t.strike_price;
  Fill.uint64_le_trunc buf t.raw_instrument_id;
  fill_price_opt buf t.leg_price;
  fill_price_opt buf t.leg_delta;
  Fill.int32_le_trunc buf t.inst_attrib_value;
  Fill.int32_le_trunc buf t.underlying_id;
  Fill.int32_le_trunc buf t.market_depth_implied;
  Fill.int32_le_trunc buf t.market_depth;
  Fill.uint32_le_trunc buf t.market_segment_id;
  Fill.uint32_le_trunc buf t.max_trade_vol;
  Fill.int32_le_trunc buf t.min_lot_size;
  Fill.int32_le_trunc buf t.min_lot_size_block;
  Fill.int32_le_trunc buf t.min_lot_size_round_lot;
  Fill.uint32_le_trunc buf t.min_trade_vol;
  Fill.int32_le_trunc buf t.contract_multiplier;
  Fill.int32_le_trunc buf t.decay_quantity;
  Fill.int32_le_trunc buf t.original_contract_size;
  Fill.uint32_le_trunc buf t.leg_instrument_id;
  Fill.int32_le_trunc buf t.leg_ratio_price_numerator;
  Fill.int32_le_trunc buf t.leg_ratio_price_denominator;
  Fill.int32_le_trunc buf t.leg_ratio_qty_numerator;
  Fill.int32_le_trunc buf t.leg_ratio_qty_denominator;
  Fill.uint32_le_trunc buf t.leg_underlying_id;
  Fill.int16_le_trunc buf t.appl_id;
  Fill.uint16_le_trunc buf t.maturity_year;
  Fill.uint16_le_trunc buf t.decay_start_date;
  Fill.uint16_le_trunc buf t.channel_id;
  Fill.uint16_le_trunc buf t.leg_count;
  Fill.uint16_le_trunc buf t.leg_index;
  Fill.tail_padded_fixed_string ~len:4 ~padding buf t.currency;
  Fill.tail_padded_fixed_string ~len:4 ~padding buf t.settl_currency;
  Fill.tail_padded_fixed_string ~len:6 ~padding buf t.secsubtype;
  Fill.tail_padded_fixed_string ~len:sym_len ~padding buf t.raw_symbol;
  Fill.tail_padded_fixed_string ~len:21 ~padding buf t.group;
  Fill.tail_padded_fixed_string ~len:5 ~padding buf t.exchange;
  Fill.tail_padded_fixed_string ~len:11 ~padding buf t.asset;
  Fill.tail_padded_fixed_string ~len:7 ~padding buf t.cfi;
  Fill.tail_padded_fixed_string ~len:7 ~padding buf t.security_type;
  Fill.tail_padded_fixed_string ~len:31 ~padding buf t.unit_of_measure;
  Fill.tail_padded_fixed_string ~len:21 ~padding buf t.underlying;
  Fill.tail_padded_fixed_string ~len:4 ~padding buf t.strike_price_currency;
  Fill.tail_padded_fixed_string ~len:sym_len ~padding buf t.leg_raw_symbol;
  InstrumentClass.to_iobuf buf t.instrument_class;
  MatchingAlgo.to_iobuf buf t.match_algorithm;
  Fill.int8_trunc buf t.main_fraction;
  Fill.int8_trunc buf t.price_display_format;
  Fill.int8_trunc buf t.sub_fraction;
  Fill.int8_trunc buf t.underlying_product;
  Fill.char
    buf
    (match t.security_update_action with
     | `Add -> 'A'
     | `Modify -> 'M'
     | `Delete -> 'D'
     | `Invalid -> '~');
  Fill.int8_trunc buf t.maturity_month;
  Fill.int8_trunc buf t.maturity_day;
  Fill.int8_trunc buf t.maturity_week;
  Fill.char buf (if t.user_defined_instrument then 'Y' else 'N');
  Fill.int8_trunc buf t.contract_multiplier_unit;
  Fill.int8_trunc buf t.flow_schedule_type;
  Fill.int8_trunc buf t.tick_rule;
  Fill.char buf t.leg_instrument_class;
  Fill.char buf t.leg_side;
  (* reserved field *)
  Fill.tail_padded_fixed_string buf ~padding ~len:17 ""
;;

let of_iobuf buf =
  let open Iobuf in
  let ts_recv = consume_ts buf in
  let min_price_increment = consume_price_opt buf in
  let display_factor = consume_price buf in
  let expiration = consume_ts_opt buf in
  let activation = consume_ts_opt buf in
  let high_limit_price = consume_price_opt buf in
  let low_limit_price = consume_price_opt buf in
  let max_price_variation = consume_price_opt buf in
  let unit_of_measure_qty = consume_price_opt buf in
  let min_price_increment_amount = consume_price_opt buf in
  let price_ratio = consume_price_opt buf in
  let strike_price = consume_price_opt buf in
  let raw_instrument_id = Consume.uint64_le_exn buf in
  let leg_price = consume_price_opt buf in
  let leg_delta = consume_price_opt buf in
  let inst_attrib_value = Consume.int32_le buf in
  let underlying_id = Consume.int32_le buf in
  let market_depth_implied = Consume.int32_le buf in
  let market_depth = Consume.int32_le buf in
  let market_segment_id = Consume.int32_le buf in
  let max_trade_vol = Consume.int32_le buf in
  let min_lot_size = Consume.int32_le buf in
  let min_lot_size_block = Consume.int32_le buf in
  let min_lot_size_round_lot = Consume.int32_le buf in
  let min_trade_vol = Consume.int32_le buf in
  let contract_multiplier = Consume.int32_le buf in
  let decay_quantity = Consume.int32_le buf in
  let original_contract_size = Consume.int32_le buf in
  let leg_instrument_id = Consume.int32_le buf in
  let leg_ratio_price_numerator = Consume.int32_le buf in
  let leg_ratio_price_denominator = Consume.int32_le buf in
  let leg_ratio_qty_numerator = Consume.int32_le buf in
  let leg_ratio_qty_denominator = Consume.int32_le buf in
  let leg_underlying_id = Consume.int32_le buf in
  let appl_id = Consume.int16_le buf in
  let maturity_year = Consume.int16_le buf in
  let decay_start_date = Consume.int16_le buf in
  let channel_id = Consume.int16_le buf in
  let leg_count = Consume.int16_le buf in
  let leg_index = Consume.int16_le buf in
  let currency = Consume.tail_padded_fixed_string ~padding ~len:4 buf in
  let settl_currency = Consume.tail_padded_fixed_string ~padding ~len:4 buf in
  let secsubtype = Consume.tail_padded_fixed_string ~padding ~len:6 buf in
  let raw_symbol = Consume.tail_padded_fixed_string ~padding ~len:sym_len buf in
  let group = Consume.tail_padded_fixed_string ~padding ~len:21 buf in
  let exchange = Consume.tail_padded_fixed_string ~padding ~len:5 buf in
  let asset = Consume.tail_padded_fixed_string ~padding ~len:11 buf in
  let cfi = Consume.tail_padded_fixed_string ~padding ~len:7 buf in
  let security_type = Consume.tail_padded_fixed_string ~padding ~len:7 buf in
  let unit_of_measure = Consume.tail_padded_fixed_string ~padding ~len:31 buf in
  let underlying = Consume.tail_padded_fixed_string ~padding ~len:21 buf in
  let strike_price_currency = Consume.tail_padded_fixed_string ~padding ~len:4 buf in
  let leg_raw_symbol = Consume.tail_padded_fixed_string ~padding ~len:sym_len buf in
  let instrument_class = InstrumentClass.of_iobuf buf in
  let match_algorithm = MatchingAlgo.of_iobuf buf in
  let main_fraction = Consume.int8 buf in
  let price_display_format = Consume.int8 buf in
  let sub_fraction = Consume.int8 buf in
  let underlying_product = Consume.int8 buf in
  let security_update_action =
    match Consume.char buf with
    | 'A' -> `Add
    | 'M' -> `Modify
    | 'D' -> `Delete
    (* Still present in legacy files. *)
    | '~' -> `Invalid
    | c -> raise_s [%message "Instrument: invalid security_update_action" ~(c : char)]
  in
  let maturity_month = Consume.int8 buf in
  let maturity_day = Consume.int8 buf in
  let maturity_week = Consume.int8 buf in
  let user_defined_instrument =
    match Consume.char buf with
    | 'Y' -> true
    | 'N' -> false
    | c -> raise_s [%message "Instrument: invalid user_defined_instrument" ~(c : char)]
  in
  let contract_multiplier_unit = Consume.int8 buf in
  let flow_schedule_type = Consume.int8 buf in
  let tick_rule = Consume.int8 buf in
  let leg_instrument_class = Consume.char buf in
  let leg_side = Consume.char buf in
  advance buf 17;
  { ts_recv
  ; min_price_increment
  ; display_factor
  ; expiration
  ; activation
  ; high_limit_price
  ; low_limit_price
  ; max_price_variation
  ; unit_of_measure_qty
  ; min_price_increment_amount
  ; price_ratio
  ; strike_price
  ; raw_instrument_id
  ; leg_price
  ; leg_delta
  ; inst_attrib_value
  ; underlying_id
  ; market_depth_implied
  ; market_depth
  ; market_segment_id
  ; max_trade_vol
  ; min_lot_size
  ; min_lot_size_block
  ; min_lot_size_round_lot
  ; min_trade_vol
  ; contract_multiplier
  ; decay_quantity
  ; original_contract_size
  ; leg_instrument_id
  ; leg_ratio_price_numerator
  ; leg_ratio_price_denominator
  ; leg_ratio_qty_numerator
  ; leg_ratio_qty_denominator
  ; leg_underlying_id
  ; appl_id
  ; maturity_year
  ; decay_start_date
  ; channel_id
  ; leg_count
  ; leg_index
  ; currency
  ; settl_currency
  ; secsubtype
  ; raw_symbol
  ; group
  ; exchange
  ; asset
  ; cfi
  ; security_type
  ; unit_of_measure
  ; underlying
  ; strike_price_currency
  ; leg_raw_symbol
  ; instrument_class
  ; match_algorithm
  ; main_fraction
  ; price_display_format
  ; sub_fraction
  ; underlying_product
  ; security_update_action
  ; maturity_month
  ; maturity_day
  ; maturity_week
  ; user_defined_instrument
  ; contract_multiplier_unit
  ; flow_schedule_type
  ; tick_rule
  ; leg_instrument_class
  ; leg_side
  }
;;

let empty =
  { ts_recv = Time_ns.epoch
  ; min_price_increment = None
  ; display_factor = Price.zero
  ; expiration = None
  ; activation = None
  ; high_limit_price = None
  ; low_limit_price = None
  ; max_price_variation = None
  ; unit_of_measure_qty = None
  ; min_price_increment_amount = None
  ; price_ratio = None
  ; strike_price = None
  ; raw_instrument_id = 0
  ; leg_price = None
  ; leg_delta = None
  ; inst_attrib_value = 0
  ; underlying_id = 0
  ; market_depth_implied = 0
  ; market_depth = 0
  ; market_segment_id = 0
  ; max_trade_vol = 0
  ; min_lot_size = 0
  ; min_lot_size_block = 0
  ; min_lot_size_round_lot = 0
  ; min_trade_vol = 0
  ; contract_multiplier = 0
  ; decay_quantity = 0
  ; original_contract_size = 0
  ; leg_instrument_id = 0
  ; leg_ratio_price_numerator = 0
  ; leg_ratio_price_denominator = 0
  ; leg_ratio_qty_numerator = 0
  ; leg_ratio_qty_denominator = 0
  ; leg_underlying_id = 0
  ; appl_id = 0
  ; maturity_year = 0
  ; decay_start_date = 0
  ; channel_id = 0
  ; leg_count = 0
  ; leg_index = 0
  ; currency = ""
  ; settl_currency = ""
  ; secsubtype = ""
  ; raw_symbol = ""
  ; group = ""
  ; exchange = ""
  ; asset = ""
  ; cfi = ""
  ; security_type = ""
  ; unit_of_measure = ""
  ; underlying = ""
  ; strike_price_currency = ""
  ; leg_raw_symbol = ""
  ; instrument_class = InstrumentClass.Bond
  ; match_algorithm = MatchingAlgo.Undefined
  ; main_fraction = 0
  ; price_display_format = 0
  ; sub_fraction = 0
  ; underlying_product = 0
  ; security_update_action = `Add
  ; maturity_month = 0
  ; maturity_day = 0
  ; maturity_week = 0
  ; user_defined_instrument = false
  ; contract_multiplier_unit = 0
  ; flow_schedule_type = 0
  ; tick_rule = 0
  ; leg_instrument_class = ' '
  ; leg_side = ' '
  }
;;

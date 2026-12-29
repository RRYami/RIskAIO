(** RIS-22b tests: one-time bare-currency curve-key normalisation at bundle load
    (JSON and DB tuple paths), true curve identities left intact, pricing/market
    resolution of normalised keys, and [drop_leading] values. *)

open Risk_core
open Risk_engine

let as_of = Calendar.of_string "2026-09-22"
let d_prev = Calendar.of_string "2026-09-21"
let money s = Money.decimal_of_string s

let grid ?(date = as_of) curve_id base =
  List.map
    (fun (tenor, tenor_years) ->
      {
        Marketdata.date;
        curve_id;
        tenor;
        tenor_years;
        zero_rate = base +. (0.0005 *. tenor_years);
      })
    Marketdata.tenors

let curve_json ?(legacy_currency = false) (r : Marketdata.curve_row) =
  let fields =
    [
      ("date", `String (Calendar.to_string r.date));
      ("tenor", `String r.tenor);
      ("tenor_years", `Float r.tenor_years);
      ("zero_rate", `Float r.zero_rate);
    ]
  in
  let key_fields =
    if legacy_currency then [ ("currency", `String r.curve_id) ]
    else [ ("curve_id", `String r.curve_id) ]
  in
  `Assoc (key_fields @ fields)

let bundle_json (curves : Marketdata.curve_row list) =
  `Assoc
    [
      ( "prices",
        `List
          [
            `Assoc
              [
                ("instrument_id", `String "EQ-EUR");
                ("date", `String (Calendar.to_string d_prev));
                ("close", `String "100.00");
                ("currency", `String "EUR");
              ];
            `Assoc
              [
                ("instrument_id", `String "EQ-EUR");
                ("date", `String (Calendar.to_string as_of));
                ("close", `String "101.00");
                ("currency", `String "EUR");
              ];
          ] );
      ( "fx",
        `List
          [
            `Assoc
              [
                ("date", `String (Calendar.to_string d_prev));
                ("currency", `String "EUR");
                ("rate_to_eur", `String "1.0");
              ];
            `Assoc
              [
                ("date", `String (Calendar.to_string as_of));
                ("currency", `String "EUR");
                ("rate_to_eur", `String "1.0");
              ];
          ] );
      ("curves", `List (List.map curve_json curves));
      ( "vols",
        `List
          [
            `Assoc
              [
                ("instrument_id", `String "EQ-EUR"); ("atm_vol_30d", `Float 0.25);
              ];
          ] );
      ("spreads", `List []);
      ( "dividends",
        `List
          [
            `Assoc
              [
                ("instrument_id", `String "EQ-EUR");
                ("dividend_yield", `Float 0.01);
              ];
          ] );
    ]

let db_tuples (curves : Marketdata.curve_row list) =
  List.map
    (fun (r : Marketdata.curve_row) ->
      {
        Risk_db.Db.date = Calendar.to_string r.date;
        curve_id = r.curve_id;
        tenor = r.tenor;
        tenor_years = r.tenor_years;
        zero_rate = r.zero_rate;
      })
    curves

let unique_curve_ids (curves : Marketdata.curve_row list) =
  List.map (fun (r : Marketdata.curve_row) -> r.curve_id) curves
  |> List.sort_uniq String.compare

(* 1. JSON bridge normalises bare ISO currency keys (both curve_id and legacy
   currency fields) and never touches true curve identities. *)
let test_json_normalises () =
  let eur_legacy =
    List.map
      (fun (r : Marketdata.curve_row) -> { r with curve_id = "EUR" })
      (grid "EUR" 0.02)
  in
  let usd_legacy =
    List.map
      (fun (r : Marketdata.curve_row) -> { r with curve_id = "USD" })
      (grid "USD" 0.035)
  in
  let curves =
    eur_legacy @ usd_legacy @ grid "GOV:EA:EUR" 0.021
    @ grid "GOV:EA_AAA:EUR" 0.019
    @ grid "FOO" 0.01
  in
  let j =
    match bundle_json curves with
    | `Assoc fields ->
        `Assoc
          (List.map
             (fun (k, v) ->
               if k = "curves" then
                 let rows =
                   List.map
                     (fun (r : Marketdata.curve_row) ->
                       let legacy = r.curve_id = "USD" in
                       curve_json ~legacy_currency:legacy r)
                     curves
                 in
                 (k, `List rows)
               else (k, v))
             fields)
    | other -> other
  in
  let bundle = Marketdata.bundle_of_yojson j in
  let got = unique_curve_ids bundle.Marketdata.curves in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "json-normalised-ids"
    [ "FOO"; "GOV:EA:EUR"; "GOV:EA_AAA:EUR"; "SWAP:EUR"; "SWAP:USD" ]
    got;
  Alcotest.check Alcotest.bool "json-no-bare-eur" false
    (List.mem "EUR" got || List.mem "USD" got)

(* 2. DB tuple path normalises bare ISO currency keys once at load. *)
let test_db_normalises () =
  let curves =
    List.map
      (fun (r : Marketdata.curve_row) -> { r with curve_id = "EUR" })
      (grid "EUR" 0.02)
    @ grid "GOV:EA:EUR" 0.021
    @ grid "GOV:EA_AAA:EUR" 0.019
  in
  let bundle =
    Risk_db.Db.bundle_of_tuples ~prices:[] ~fx:[] ~curves:(db_tuples curves)
      ~vols:[] ~spreads:[] ~dividends:[]
  in
  let got = unique_curve_ids bundle.Marketdata.curves in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "db-normalised-ids"
    [ "GOV:EA:EUR"; "GOV:EA_AAA:EUR"; "SWAP:EUR" ]
    got;
  Alcotest.check Alcotest.bool "db-no-bare-eur" false (List.mem "EUR" got)

(* 3. True curve identities are never aliased to each other or to SWAP:EUR. *)
let test_gov_identities_distinct () =
  Alcotest.check Alcotest.string "normalise-gov-ea" "GOV:EA:EUR"
    (Marketdata.normalise_curve_id "GOV:EA:EUR");
  Alcotest.check Alcotest.string "normalise-gov-ea-aaa" "GOV:EA_AAA:EUR"
    (Marketdata.normalise_curve_id "GOV:EA_AAA:EUR");
  Alcotest.check Alcotest.string "normalise-bare-eur" "SWAP:EUR"
    (Marketdata.normalise_curve_id "EUR");
  Alcotest.check Alcotest.string "normalise-non-iso" "FOO"
    (Marketdata.normalise_curve_id "FOO");
  let curves =
    grid "GOV:EA:EUR" 0.021
    @ grid "GOV:EA_AAA:EUR" 0.019
    @ List.map
        (fun (r : Marketdata.curve_row) -> { r with curve_id = "EUR" })
        (grid "EUR" 0.02)
  in
  let bundle = Marketdata.bundle_of_yojson (bundle_json curves) in
  let by_id cid =
    List.find
      (fun (r : Marketdata.curve_row) -> r.curve_id = cid)
      bundle.Marketdata.curves
  in
  let ea = by_id "GOV:EA:EUR" and aaa = by_id "GOV:EA_AAA:EUR" in
  Alcotest.check Alcotest.bool "distinct-rates" true
    (ea.zero_rate <> aaa.zero_rate);
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "all-three-identities"
    [ "GOV:EA:EUR"; "GOV:EA_AAA:EUR"; "SWAP:EUR" ]
    (unique_curve_ids bundle.Marketdata.curves)

(* 4. Pricing and market factors resolve the normalised SWAP:<ccy> keys. *)
let test_pricing_market_normalised () =
  let curves =
    List.map
      (fun (r : Marketdata.curve_row) -> { r with curve_id = "EUR" })
      (grid ~date:d_prev "EUR" 0.02)
    @ List.map
        (fun (r : Marketdata.curve_row) -> { r with curve_id = "EUR" })
        (grid ~date:as_of "EUR" 0.02)
  in
  let bundle = Marketdata.bundle_of_yojson (bundle_json curves) in
  let state = Market.market_state bundle as_of in
  Alcotest.check Alcotest.bool "state-has-swap-eur" true
    (List.mem_assoc "SWAP:EUR" state.Market.curves);
  Alcotest.check Alcotest.bool "state-no-bare-eur" false
    (List.mem_assoc "EUR" state.Market.curves);
  let underlying : Refdata.instrument_record =
    {
      Refdata.instrument_id = "EQ-EUR";
      inst_type = Refdata.Equity;
      currency = "EUR";
      terms = [];
      overlay = false;
      base_instrument_id = None;
    }
  in
  let option_inst : Refdata.instrument_record =
    {
      Refdata.instrument_id = "OPT-EUR";
      inst_type = Refdata.Listed_option;
      currency = "EUR";
      terms =
        [
          ("underlying_instrument_id", `String "EQ-EUR");
          ("strike", `Float 100.0);
          ("expiry", `String "2027-06-18");
          ("call_put", `String "CALL");
          ("style", `String "EUROPEAN");
          ("multiplier", `Float 100.0);
        ];
      overlay = false;
      base_instrument_id = None;
    }
  in
  let holding : Holdings.holding_row =
    {
      Holdings.instrument_id = "OPT-EUR";
      quantity = money "1";
      market_value_local = money "0";
      currency = "";
      price = None;
      raw_identifier = "";
      raw_identifier_type = "";
    }
  in
  let book =
    Pricing.build_book [ holding ]
      [ ("EQ-EUR", underlying); ("OPT-EUR", option_inst) ]
      state "EUR" None
  in
  (match book.Pricing.options with
  | [ (o : Pricing.option_spec) ] ->
      Alcotest.check Alcotest.string "option-curve-swap" "SWAP:EUR"
        o.Pricing.discount_curve
  | _ -> Alcotest.fail "expected one option");
  let print_curve_ids = Pricing.curve_ids book in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "book-curve-ids" [ "SWAP:EUR" ] print_curve_ids;
  let factors =
    Market.build_factors bundle ~equity_ids:(Pricing.equity_ids book)
      ~fx_ccys:(Pricing.currencies book) ~curve_ccys:(Pricing.curve_ids book)
      ~history_days:None
  in
  let has_factor name = List.mem_assoc name factors.Market.index in
  Alcotest.check Alcotest.bool "factor-equity" true (has_factor "EQ:EQ-EUR");
  Alcotest.check Alcotest.bool "factor-ir-swap-eur" true
    (has_factor "IR:SWAP:EUR:1Y");
  Alcotest.check Alcotest.bool "factor-ir-bare-eur" false
    (has_factor "IR:EUR:1Y");
  let pricer = Pricing.make_pricer book state factors in
  let shocks = [| Array.make (Market.size factors) 0. |] in
  let vals = Pricing.values pricer shocks () in
  Alcotest.check Alcotest.int "values-shape" 1 (Array.length vals);
  Alcotest.check Alcotest.int "values-cols" 1 (Array.length vals.(0));
  Alcotest.check Alcotest.bool "option-finite-positive" true
    (Float.is_finite vals.(0).(0) && vals.(0).(0) > 0.)

(* 5. drop_leading drops leading elements and keeps the actual trailing values. *)
let test_drop_leading_values () =
  let dates = [ "2024-01-02"; "2024-01-03"; "2024-01-04"; "2024-01-05" ] in
  let values = [ "0.010"; "0.012"; "0.015"; "0.014" ] in
  let panel_csv =
    "date,series_id,value,currency,unit\n"
    ^ String.concat ""
        (List.map2
           (fun d v -> Printf.sprintf "%s,SPRD:S,%s,USD,spread\n" d v)
           dates values)
  in
  let meta_csv =
    "series_id,name,family,currency,unit,freq,adjustment,source,quote_convention\n\
     SPRD:S,Spread,credit,USD,spread,D,none,synthetic,\n"
  in
  let manifest_json = {|{"contract_version":1,"vintage":"test-v1"}|} in
  let panel = Stress_panel.of_csv_strings ~panel_csv ~meta_csv ~manifest_json in
  let base =
    Factors.spec_of "D" "test" (Factors.Diff_series "SPRD:S") Factors.Diff
  in
  (match Factors.spec_to_yojson { base with drop_leading = 1 } with
  | `Assoc fields ->
      Alcotest.check
        (Alcotest.option Alcotest.int)
        "json-lag-key" (Some 1)
        (List.assoc_opt "lag" fields
        |> Option.map (function `Int i -> i | _ -> -1));
      Alcotest.check Alcotest.bool "json-no-drop-leading-key" false
        (List.mem_assoc "drop_leading" fields)
  | _ -> Alcotest.fail "spec_to_yojson not an object");
  let _, col = Factors.build_one panel base in
  Alcotest.check (Alcotest.float 1e-12) "base-0" 0.002 col.(0);
  Alcotest.check (Alcotest.float 1e-12) "base-1" 0.003 col.(1);
  Alcotest.check (Alcotest.float 1e-12) "base-2" (-0.001) col.(2);
  let dates_drop1, col_drop1 =
    Factors.build_one panel { base with drop_leading = 1 }
  in
  Alcotest.check Alcotest.int "drop1-len" 2 (Array.length col_drop1);
  Alcotest.check (Alcotest.float 1e-12) "drop1-v0" 0.003 col_drop1.(0);
  Alcotest.check (Alcotest.float 1e-12) "drop1-v1" (-0.001) col_drop1.(1);
  Alcotest.check Alcotest.string "drop1-date0" "2024-01-04"
    (Calendar.to_string dates_drop1.(0));
  Alcotest.check Alcotest.string "drop1-date1" "2024-01-05"
    (Calendar.to_string dates_drop1.(1));
  let dates_drop2, col_drop2 =
    Factors.build_one panel { base with drop_leading = 2 }
  in
  Alcotest.check Alcotest.int "drop2-len" 1 (Array.length col_drop2);
  Alcotest.check (Alcotest.float 1e-12) "drop2-v0" (-0.001) col_drop2.(0);
  Alcotest.check Alcotest.string "drop2-date0" "2024-01-05"
    (Calendar.to_string dates_drop2.(0));
  match
    try
      ignore (Factors.build_one panel { base with drop_leading = -1 });
      None
    with Factors.Factor_error _ -> Some ()
  with
  | Some () -> ()
  | None -> Alcotest.fail "accepted negative drop_leading"

let () =
  Alcotest.run "risk-ai-ris-22b"
    [
      ( "ris-22b",
        [
          Alcotest.test_case "json-normalises" `Quick test_json_normalises;
          Alcotest.test_case "db-normalises" `Quick test_db_normalises;
          Alcotest.test_case "gov-identities-distinct" `Quick
            test_gov_identities_distinct;
          Alcotest.test_case "pricing-market-normalised" `Quick
            test_pricing_market_normalised;
          Alcotest.test_case "drop-leading-values" `Quick
            test_drop_leading_values;
        ] );
    ]

(** RIS-21b tests: stress and carry conventions (P2-9, P2-12, P2-13).

    Covers the equity excess-return convention, log-return macro factors for
    EQ_*/FX_*_BASKET/CMD_OIL (a -20% level move maps to ln 0.8), and averaging
    of stray credit-tenor predictions with the diagnostic count. No fixtures
    required. *)

open Risk_core
open Risk_engine

let eps = Alcotest.float 1e-12
let eps5 = Alcotest.float 1e-5
let money = Money.decimal_of_string

let curve_grid date =
  List.map
    (fun (tenor, tenor_years) ->
      {
        Marketdata.date;
        curve_id = "GOV:EA_AAA:EUR";
        tenor;
        tenor_years;
        zero_rate = 0.02 +. (0.0005 *. tenor_years);
      })
    Marketdata.tenors

let instrument iid ty ccy : Refdata.instrument_record =
  {
    Refdata.instrument_id = iid;
    inst_type = ty;
    currency = ccy;
    terms = [];
    overlay = false;
    base_instrument_id = None;
  }

let holding iid qty : Holdings.holding_row =
  {
    Holdings.instrument_id = iid;
    quantity = money qty;
    market_value_local = money "0";
    currency = "";
    price = None;
    raw_identifier = "";
    raw_identifier_type = "";
  }

(* --- a. P2-9: equity returns are excess returns --- *)

let test_excess_return_convention () =
  let as_of = Calendar.of_string "2026-09-22" in
  let bundle : Marketdata.bundle =
    {
      prices =
        [
          {
            Marketdata.instrument_id = "EQ";
            date = as_of;
            close = money "100.00";
            currency = "EUR";
          };
          {
            Marketdata.instrument_id = "ETF";
            date = as_of;
            close = money "100.00";
            currency = "EUR";
          };
          {
            Marketdata.instrument_id = "FUND";
            date = as_of;
            close = money "100.00";
            currency = "EUR";
          };
        ];
      fx =
        [
          {
            Marketdata.date = as_of;
            currency = "EUR";
            rate_to_eur = money "1.0";
          };
        ];
      curves = curve_grid as_of;
      vols = [];
      spreads = [];
      dividends =
        [
          { Marketdata.instrument_id = "EQ"; dividend_yield = 0.05 };
          { Marketdata.instrument_id = "ETF"; dividend_yield = 0.04 };
          { Marketdata.instrument_id = "FUND"; dividend_yield = 0.03 };
        ];
    }
  in
  let state = Market.market_state bundle as_of in
  let instruments =
    [
      ("EQ", instrument "EQ" Refdata.Equity "EUR");
      ("ETF", instrument "ETF" Refdata.Etf "EUR");
      ("FUND", instrument "FUND" Refdata.Fund "EUR");
    ]
  in
  let book =
    Pricing.build_book
      [ holding "EQ" "2"; holding "ETF" "3"; holding "FUND" "4" ]
      instruments state "EUR" None
  in
  let names = [| "EQ:EQ"; "EQ:ETF"; "EQ:FUND" |] in
  let factors : Market.factor_set =
    {
      names;
      index = [ ("EQ:EQ", 0); ("EQ:ETF", 1); ("EQ:FUND", 2) ];
      history = [||];
      return_dates = [||];
    }
  in
  let pricer = Pricing.make_pricer book state factors in
  let base = Pricing.base_values pricer in
  Alcotest.check eps "base-eq" 200. base.(0);
  Alcotest.check eps "base-etf" 300. base.(1);
  Alcotest.check eps "base-fund" 400. base.(2);
  let zero = [| 0.; 0.; 0. |] in
  (* Zero shock at a 10-day horizon: no risk-free/dividend carry drifts the
     linear position (excess-return convention). *)
  let aged = (Pricing.values pricer [| zero |] ~horizon_days:10 ()).(0) in
  Alcotest.check eps "aged-eq-no-carry" base.(0) aged.(0);
  Alcotest.check eps "aged-etf-no-carry" base.(1) aged.(1);
  Alcotest.check eps "aged-fund-no-carry" base.(2) aged.(2);
  (* A log shock scales S0 * exp(shock), identically at h = 0 and h = 10. *)
  let log_up = Float.log 1.1 in
  let shock = [| log_up; 0.; 0. |] in
  let v0 = (Pricing.values pricer [| shock |] ~horizon_days:0 ()).(0) in
  let v10 = (Pricing.values pricer [| shock |] ~horizon_days:10 ()).(0) in
  Alcotest.check eps5 "eq-log-shock" (200. *. 1.1) v0.(0);
  Alcotest.check eps5 "eq-log-shock-aged" (200. *. 1.1) v10.(0);
  Alcotest.check eps "no-horizon-drift" v0.(0) v10.(0)

(* --- b. P2-12: log-return macro factor mapping --- *)

let panel_header = "date,series_id,value,currency,unit"

let meta_header =
  "series_id,name,family,currency,unit,freq,adjustment,source,quote_convention"

let macro_series =
  [
    ("IDX:SPX", "equity_index", "index_level");
    ("IDX:SXXP", "equity_index", "index_level");
    ("IDX:TOPIX", "equity_index", "index_level");
    ("IDX:FTSE", "equity_index", "index_level");
    ("IDX:HSI", "equity_index", "index_level");
    ("FX:USD", "fx", "fx_rate");
    ("FX:GBP", "fx", "fx_rate");
    ("FX:JPY", "fx", "fx_rate");
    ("FUT:OIL", "commodity", "price");
  ]

(* Two observations; every series falls 20% on day 2. *)
let drop20_panel () =
  let d1 = "2024-01-01" and d2 = "2024-01-02" in
  let panel_csv =
    let b = Buffer.create 1024 in
    Buffer.add_string b (panel_header ^ "\n");
    List.iter
      (fun (d, v) ->
        List.iter
          (fun (sid, _, unit) ->
            Printf.bprintf b "%s,%s,%.17g,USD,%s\n" d sid v unit)
          macro_series)
      [ (d1, 100.); (d2, 80.) ];
    Buffer.contents b
  in
  let meta_csv =
    meta_header ^ "\n"
    ^ String.concat ""
        (List.map
           (fun (sid, family, unit) ->
             Printf.sprintf "%s,%s,%s,USD,%s,D,synthetic,test,\n" sid sid family
               unit)
           macro_series)
  in
  Stress_panel.of_csv_strings ~panel_csv ~meta_csv
    ~manifest_json:{|{"contract_version":1,"vintage":"test-v1"}|}

let mvp_spec id =
  List.find
    (fun (s : Factors.factor_spec) -> String.equal s.id id)
    Factors.mvp_specs

let test_log_return_factors () =
  let panel = drop20_panel () in
  let check_log id =
    let spec = mvp_spec id in
    Alcotest.check Alcotest.bool (id ^ " uses log return") true
      (spec.Factors.ret_type = Factors.Log_return);
    let _, col = Factors.build_one panel spec in
    Alcotest.check eps5 (id ^ " -20% -> ln(0.8)") (Float.log 0.8) col.(0)
  in
  List.iter check_log
    [
      "EQ_WORLD";
      "EQ_EUROPE";
      "EQ_US";
      "EQ_JP";
      "FX_USD_BASKET";
      "FX_EUR_BASKET";
      "CMD_OIL";
    ];
  (* A macro shock is already a log shock: translation passes the predicted
     instrument log return straight through to EQ: without a second log. *)
  let fp : Factors.factor_panel =
    {
      ids = [| "EQ_WORLD" |];
      dates =
        [| Calendar.of_string "2024-01-01"; Calendar.of_string "2024-01-02" |];
      values = [| [| Float.log 0.8 |]; [| -0.1 |] |];
    }
  in
  let orth = Orthogonalize.orthogonalize fp.ids fp.values in
  let fit : Stress_model.fit =
    {
      target_kind = Stress_model.Instrument;
      target_id = "IDX:SPX";
      beta_z = [| 1. |];
      beta_orig = [| 1. |];
      se_orig = [| 0. |];
      attrib = [| 0. |];
      mean_y = 0.;
      sigma = 0.;
      r2 = 0.;
    }
  in
  let model : Stress_model.model = { orth; lambda = 0.; fits = [ fit ] } in
  let tr = Stress.translate model [| Float.log 0.8 |] in
  Alcotest.check eps5 "EQ shock ln(0.8)" (Float.log 0.8)
    (List.assoc "EQ:IDX:SPX" tr.engine_shocks)

let test_normalise_log_return_units () =
  let def : Stress.scenario_def_row =
    {
      scenario_id = "U";
      version = 1;
      label = "U";
      narrative = "";
      kind = "hypothetical";
      horizon_days = 1;
      status = "approved";
    }
  in
  let via_rows factor_id value unit =
    let row : Stress.scenario_shock_row =
      {
        scenario_id = "U";
        version = 1;
        factor_id;
        factor_spec_version = "v1";
        shock_value = value;
        unit;
      }
    in
    match Stress.scenario_of_rows [ def ] [ row ] with
    | [ sc ] -> List.hd sc.Stress.shocks
    | _ -> Alcotest.fail "expected one scenario"
  in
  let check name factor_id value unit expected =
    let direct =
      List.hd (Stress.normalise_units [ { Stress.factor_id; value; unit } ])
    in
    Alcotest.check eps5 (name ^ " normalise") expected direct.Stress.value;
    Alcotest.check Alcotest.string (name ^ " normalise unit") "decimal"
      direct.Stress.unit;
    let from_rows = via_rows factor_id value unit in
    Alcotest.check eps5
      (name ^ " scenario_of_rows")
      expected from_rows.Stress.value;
    Alcotest.check Alcotest.string
      (name ^ " scenario_of_rows unit")
      "decimal" from_rows.Stress.unit
  in
  check "EQ_WORLD -20 pct" "EQ_WORLD" (-20.) "pct" (Float.log 0.8);
  check "EQ_WORLD simple_return -0.2" "EQ_WORLD" (-0.2) "simple_return"
    (Float.log 0.8);
  check "EQ_WORLD log_return -0.22314" "EQ_WORLD" (-0.22314) "log_return"
    (-0.22314);
  check "RATE_USD_LEVEL 100 bp_diff" "RATE_USD_LEVEL" 100. "bp_diff" 0.01

(* --- c. P2-13: stray credit-tenor averaging + diagnostic count --- *)

let orth_values = [| [| 1.; 1. |]; [| 0.; 1. |]; [| -1.; 0. |]; [| 0.; -2. |] |]

let st_fit kind id beta_orig : Stress_model.fit =
  let p = Array.length beta_orig in
  {
    target_kind = kind;
    target_id = id;
    beta_z = Array.make p 0.;
    beta_orig;
    se_orig = Array.make p 0.;
    attrib = Array.make p 0.;
    mean_y = 0.;
    sigma = 0.;
    r2 = 0.;
  }

let test_credit_tenor_averaging () =
  let fp : Factors.factor_panel =
    {
      ids = [| "F1"; "F2" |];
      dates =
        [
          Calendar.of_string "2024-01-02";
          Calendar.of_string "2024-01-03";
          Calendar.of_string "2024-01-04";
          Calendar.of_string "2024-01-05";
        ]
        |> Array.of_list;
      values = orth_values;
    }
  in
  let orth = Orthogonalize.orthogonalize fp.ids fp.values in
  let model : Stress_model.model =
    {
      orth;
      lambda = 0.;
      fits =
        [
          st_fit Stress_model.Curve_tenor "RATING:BBB:EUR:2Y" [| 1.; 0. |];
          st_fit Stress_model.Curve_tenor "RATING:BBB:EUR:5Y" [| 0.; 1. |];
          st_fit Stress_model.Curve_tenor "RATING:CCC:EUR:2Y" [| 1.; 1. |];
        ];
    }
  in
  let tr = Stress.translate model [| 0.1; 0.2 |] in
  (* Two stray tenor fits on RATING:BBB:EUR give (0.1 + 0.2)/2 = 0.15, not
     their sum 0.3. *)
  Alcotest.check eps "credit-mean" 0.15
    (List.assoc "RATING:BBB:EUR" tr.spread_shift);
  Alcotest.check eps "credit-single" 0.3
    (List.assoc "RATING:CCC:EUR" tr.spread_shift);
  Alcotest.check
    (Alcotest.list (Alcotest.pair Alcotest.string Alcotest.int))
    "credit-counts"
    [ ("RATING:BBB:EUR", 2); ("RATING:CCC:EUR", 1) ]
    tr.credit_tenor_counts;
  (* The same counts are exposed in macro stress row metadata and top-level
     run diagnostics. *)
  let scenario : Stress.scenario =
    {
      id = "S";
      label = "S";
      kind = Stress.Hypothetical;
      horizon_days = 1;
      shocks = [];
      window = None;
    }
  in
  let start = Calendar.of_string "2025-01-02" in
  let dates = Array.init 260 (fun i -> Calendar.add_business_days start i) in
  let last = dates.(259) in
  let bundle : Marketdata.bundle =
    {
      prices =
        Array.to_list dates
        |> List.mapi (fun i d ->
               {
                 Marketdata.instrument_id = "E1";
                 date = d;
                 close =
                   money
                     (Printf.sprintf "%.8f"
                        (100. *. exp (0.01 *. Float.sin (float_of_int i))));
                 currency = "EUR";
               });
      fx =
        [
          {
            Marketdata.date = last;
            currency = "EUR";
            rate_to_eur = money "1.0";
          };
        ];
      curves = curve_grid last;
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  let inst = instrument "E1" Refdata.Equity "EUR" in
  let inputs : Run.engine_inputs =
    {
      holdings = [ holding "E1" "1" ];
      instruments = [ ("E1", inst) ];
      bundle;
      as_of = last;
      base_currency = "EUR";
      row_portfolios = None;
      surf_fits = [];
    }
  in
  let config =
    {
      Config.default with
      history_days = 250;
      horizons = [ 1 ];
      confidences = [ 0.95 ];
      stress = [];
      stress_macro = [ scenario ];
      historical_windows = [];
      worst_window_days = 0;
      curve_pcs = 0;
      vol_pcs = 0;
      method_ = Config.Historical;
    }
  in
  let macro : Run.macro_stress =
    {
      model;
      factor_panel = fp;
      specs = [];
      hierarchy_version = "H1";
      data_vintage = "test";
      cv_scheme = "test";
    }
  in
  let res = Run.run_engine inputs config ~macro_stress:(Some macro) () in
  match List.assoc_opt "credit_tenor_counts" res.Run.diagnostics with
  | Some (`Assoc entries) ->
      Alcotest.check
        (Alcotest.option Alcotest.int)
        "diag-bbb-count" (Some 2)
        (match List.assoc_opt "RATING:BBB:EUR" entries with
        | Some (`Int n) -> Some n
        | _ -> None);
      Alcotest.check
        (Alcotest.option Alcotest.int)
        "diag-ccc-count" (Some 1)
        (match List.assoc_opt "RATING:CCC:EUR" entries with
        | Some (`Int n) -> Some n
        | _ -> None)
  | _ -> Alcotest.fail "missing credit_tenor_counts diagnostic"

let () =
  Alcotest.run "risk-ai-ris-21b"
    [
      ( "excess-return",
        [
          Alcotest.test_case "equity-etf-fund-no-carry" `Quick
            test_excess_return_convention;
        ] );
      ( "log-returns",
        [
          Alcotest.test_case "eq-fx-oil-ln-0.8" `Quick test_log_return_factors;
          Alcotest.test_case "normalise-and-rows-units" `Quick
            test_normalise_log_return_units;
        ] );
      ( "credit-tenor",
        [
          Alcotest.test_case "average-and-diagnostic-count" `Quick
            test_credit_tenor_averaging;
        ] );
    ]

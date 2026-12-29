(** RIS-18 tests: stress ageing (1d default, configurable horizons), shock
    units, inclusive historical windows, worst-window start labels, and config
    JSON defaults. No fixtures required. *)

open Risk_core
open Risk_engine

let eps = Alcotest.float 1e-12
let eps9 = Alcotest.float 1e-9
let money = Money.decimal_of_string

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let instrument iid ty ccy terms : Refdata.instrument_record =
  {
    Refdata.instrument_id = iid;
    inst_type = ty;
    currency = ccy;
    terms;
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

let gov_terms () =
  [
    ("maturity", `String "2035-06-15");
    ("coupon_rate", `Float 0.025);
    ("coupon_frequency", `Int 1);
    ("country", `String "DE");
    ("issuer", `String "DE sovereign");
    ("issuer_rating", `String "AAA");
    ("bond_rating", `String "AAA");
    ("par_value", `Float 100.);
    ("issue_date", `String "2020-06-15");
  ]

let corp_terms () =
  [
    ("maturity", `String "2030-03-01");
    ("coupon_rate", `Float 0.045);
    ("coupon_frequency", `Int 2);
    ("country", `String "US");
    ("issuer", `String "US energy co 0");
    ("issuer_rating", `String "BBB");
    ("bond_rating", `String "BBB");
    ("par_value", `Float 100.);
    ("issue_date", `String "2020-03-01");
  ]

let curve_rows curve_id base dates =
  List.concat_map
    (fun date ->
      List.map
        (fun (tenor, yrs) ->
          {
            Marketdata.date;
            curve_id;
            tenor;
            tenor_years = yrs;
            zero_rate = base +. (0.0005 *. yrs);
          })
        Marketdata.tenors)
    dates

let ir_names curve_id =
  Array.of_list
    (List.map
       (fun (tenor, _) -> "IR:" ^ curve_id ^ ":" ^ tenor)
       Marketdata.tenors)

let ir_factor_set ?(history = [||]) ?(return_dates = [||]) curve_id =
  let names = ir_names curve_id in
  let index =
    Array.to_list (Array.mapi (fun i name -> (name, i)) names)
  in
  ({ Market.names; index; history; return_dates } : Market.factor_set)

(** Bond book with a single as-of market snapshot. May use manual factor
    histories for deterministic ageing/window tests. *)
let bond_setup () =
  let as_of = Calendar.of_string "2024-08-22" in
  let bundle : Marketdata.bundle =
    {
      prices =
        [
          {
            Marketdata.instrument_id = "DUMMY";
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
      curves = curve_rows "GOV:DE:EUR" 0.02 [ as_of ];
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  let state = Market.market_state bundle as_of in
  let inst = instrument "GOV-DE" Refdata.Gov_bond "EUR" (gov_terms ()) in
  let book =
    Pricing.build_book [ holding "GOV-DE" "10" ] [ ("GOV-DE", inst) ] state
      "EUR" None
  in
  (book, inst, state)

let find_row rows key measure =
  List.find
    (fun (r : Run.result_row) ->
      String.equal r.view "stress" && r.key = Some key
      && String.equal r.measure measure)
    rows

let slice_int (r : Run.result_row) key =
  match List.assoc_opt key r.slice with
  | Some (`Int i) -> i
  | _ -> Alcotest.failf "missing int slice %s" key

let slice_string (r : Run.result_row) key =
  match List.assoc_opt key r.slice with
  | Some (`String s) -> s
  | _ -> Alcotest.failf "missing string slice %s" key

let stress_config ?(stress = []) ?(historical_windows = [])
    ?(worst_window_days = 0) ?(worst_window_horizon_days = 1) () :
    Config.run_config =
  {
    Config.default with
    stress;
    historical_windows;
    worst_window_days;
    worst_window_horizon_days;
  }

let pnl_of pricer nav shocks horizon_days =
  let vals = Pricing.values pricer [| shocks |] ~horizon_days () in
  Array.fold_left ( +. ) 0. vals.(0) -. nav

(* --- a. ageing --- *)

let test_ageing () =
  let book, inst, state = bond_setup () in
  let factors = ir_factor_set "GOV:DE:EUR" in
  let pricer = Pricing.make_pricer book state factors in
  let v0 = Pricing.base_values pricer in
  let nav = Array.fold_left ( +. ) 0. v0 in
  let instruments = [ ("GOV-DE", inst) ] in
  let mk_sc horizon : Config.stress_scenario =
    {
      Config.id = "HYP";
      label = "hyp";
      shocks =
        [ { Config.kind = Rates; size = 100.; scope = All; target = None } ];
      horizon_days = horizon;
    }
  in
  let expected sc h =
    let vec, vol_shift = Run.hypothetical sc factors instruments book in
    let vals =
      Pricing.values pricer [| vec |] ~horizon_days:h ~vol_shift ()
    in
    Array.fold_left ( +. ) 0. vals.(0) -. nav
  in
  let sc1 = mk_sc 1 in
  let rows1 =
    Run.stress_rows pricer book v0 nav factors instruments
      (stress_config ~stress:[ sc1 ] ())
  in
  let row1 = find_row rows1 "HYP" "pnl" in
  Alcotest.check eps9 "h1 matches Pricing.values" (expected sc1 1) row1.value;
  Alcotest.check Alcotest.int "h1 meta" 1 (slice_int row1 "horizon_days");
  Alcotest.check Alcotest.bool "h1 differs from h0" true
    (abs_float (row1.value -. expected sc1 0) > 1e-8);
  let sc5 = mk_sc 5 in
  let rows5 =
    Run.stress_rows pricer book v0 nav factors instruments
      (stress_config ~stress:[ sc5 ] ())
  in
  let row5 = find_row rows5 "HYP" "pnl" in
  Alcotest.check eps9 "h5 matches Pricing.values" (expected sc5 5) row5.value;
  Alcotest.check Alcotest.int "h5 meta" 5 (slice_int row5 "horizon_days");
  Alcotest.check Alcotest.bool "h5 differs from h1" true
    (abs_float (row5.value -. row1.value) > 1e-8)

let st_fit kind id beta_orig =
  let p = Array.length beta_orig in
  Stress_model.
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

let test_macro_ageing () =
  let d1 = Calendar.of_string "2024-08-21" in
  let d2 = Calendar.of_string "2024-08-22" in
  let bundle : Marketdata.bundle =
    {
      prices =
        List.map
          (fun date ->
            {
              Marketdata.date;
              instrument_id = "DUMMY";
              close = money "100.00";
              currency = "EUR";
            })
          [ d1; d2 ];
      fx =
        List.concat_map
          (fun date ->
            [
              {
                Marketdata.date;
                currency = "EUR";
                rate_to_eur = money "1.0";
              };
              {
                Marketdata.date;
                currency = "USD";
                rate_to_eur = money "0.9";
              };
            ])
          [ d1; d2 ];
      curves =
        curve_rows "SWAP:USD" 0.035 [ d1; d2 ]
        @ curve_rows "ISSUER:US energy co 0:USD" 0.05 [ d1; d2 ];
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  let state = Market.market_state bundle d2 in
  let inst = instrument "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let book =
    Pricing.build_book [ holding "C1" "5" ] [ ("C1", inst) ] state "EUR" None
  in
  let factors =
    Market.build_factors bundle ~equity_ids:[] ~fx_ccys:[ "USD" ]
      ~curve_ccys:[ "ISSUER:US energy co 0:USD"; "SWAP:USD" ]
      ~history_days:(Some 1)
  in
  let pricer = Pricing.make_pricer book state factors in
  let values =
    [|
      [| 1.; 1. |];
      [| 0.; 1. |];
      [| -1.; 0. |];
      [| 0.; -2. |];
    |]
  in
  let fp : Factors.factor_panel =
    {
      ids = [| "EQ_WORLD"; "CRED_IG" |];
      dates =
        Array.of_list
          (List.map Calendar.of_string
             [ "2024-01-02"; "2024-01-03"; "2024-01-04"; "2024-01-05" ]);
      values;
    }
  in
  let orth = Orthogonalize.orthogonalize fp.ids fp.values in
  let fit =
    st_fit Stress_model.Credit_curve "ISSUER:US energy co 0:USD" [| 0.; 1. |]
  in
  let macro : Run.macro_stress =
    {
      model = { orth; lambda = 0.; fits = [ fit ] };
      factor_panel = fp;
      specs = [];
      hierarchy_version = "H1";
      data_vintage = "test";
      cv_scheme = "expanding-window";
    }
  in
  let sc : Stress.scenario =
    {
      id = "CRED_UP";
      label = "CRED_UP";
      kind = Stress.Hypothetical;
      horizon_days = 3;
      shocks =
        [
          Stress.
            { factor_id = "CRED_IG"; value = 150.; unit = "bp_diff" };
        ];
      window = None;
    }
  in
  let v0 = Pricing.base_values pricer in
  let nav = Array.fold_left ( +. ) 0. v0 in
  let rows = Run.macro_stress_rows pricer book v0 nav factors macro [ sc ] in
  let row = find_row rows "CRED_UP" "pnl" in
  Alcotest.check Alcotest.int "macro horizon meta" 3
    (slice_int row "horizon_days");
  let zero = Array.make (Market.size factors) 0. in
  let expected =
    Array.fold_left ( +. ) 0.
      (Pricing.values pricer [| zero |] ~horizon_days:3
         ~spread_shift:[ ("ISSUER:US energy co 0:USD", 0.015) ]
         ()).(0)
    -. nav
  in
  Alcotest.check eps9 "macro h3 pnl" expected row.value;
  let expected_h0 =
    Array.fold_left ( +. ) 0.
      (Pricing.values pricer [| zero |] ~horizon_days:0
         ~spread_shift:[ ("ISSUER:US energy co 0:USD", 0.015) ]
         ()).(0)
    -. nav
  in
  Alcotest.check Alcotest.bool "macro h3 differs from h0" true
    (abs_float (row.value -. expected_h0) > 1e-8)

(* --- b. shock units --- *)

let shock ?(unit = "decimal") factor_id value : Stress.macro_shock =
  { Stress.factor_id; value; unit }

let expect_stress_error name f predicate =
  match
    try
      ignore (f ());
      None
    with Stress.Stress_error msg -> Some msg
  with
  | Some msg ->
      if not (predicate msg) then
        Alcotest.failf "%s: unexpected message %S" name msg
  | None -> Alcotest.failf "%s: expected Stress_error" name

let test_units () =
  let norm ?(specs = []) shocks = Stress.normalise_units ~specs shocks in
  let out =
    norm
      [
        shock ~unit:"bp_diff" "RATE_USD_LEVEL" 100.;
        shock ~unit:"bp" "CRED_IG" 50.;
        shock ~unit:"vol_pts" "VOL_EQ_VIX" 10.;
        shock ~unit:"points" "VOL_RATES" 3.;
        shock ~unit:"pct_change" "EQ_WORLD" 5.;
        shock ~unit:"pct" "FX_EUR_BASKET" (-2.);
        shock ~unit:"decimal" "CRED_HY" 0.001;
        shock ~unit:"diff" "RATE_EUR_LEVEL" 0.002;
        shock ~unit:"factor_units" "UNKNOWN_X" 7.;
        shock ~unit:"log_return" "EQ_US" 0.03;
        shock ~unit:"simple_return" "CMD_OIL" 0.04;
      ]
  in
  List.iter
    (fun (s : Stress.macro_shock) ->
      Alcotest.check Alcotest.string "normalised unit" "decimal" s.unit)
    out;
  (* EQ_*/FX_*_BASKET/CMD_OIL are log-return factors (RIS-21b): pct shocks
     convert via log1p, simple_return via log1p, log_return passes through. *)
  let expected =
    [
      0.01;
      0.005;
      10.;
      3.;
      Float.log1p 0.05;
      Float.log1p (-0.02);
      0.001;
      0.002;
      7.;
      0.03;
      Float.log1p 0.04;
    ]
  in
  List.iter2
    (fun (s : Stress.macro_shock) e -> Alcotest.check eps "unit-value" e s.value)
    out expected;
  let specs =
    [
      Factors.spec_of "CUSTOM_VOL" "vol" (Factors.Diff_series "VOL:X")
        Factors.Diff;
      Factors.spec_of "CUSTOM_RATE" "other" (Factors.Diff_series "YLD:X")
        Factors.Diff;
      Factors.spec_of "RATE_LIKE_RETURN" "equity"
        (Factors.Weighted { constituents = [ "IDX:A" ]; weights = [ 1. ] })
        Factors.Simple;
      Factors.spec_of "CUSTOM_CREDIT" "credit" (Factors.Diff_series "SPRD:X")
        Factors.Simple;
    ]
  in
  let from_specs =
    norm ~specs
      [
        shock ~unit:"vol_pts" "CUSTOM_VOL" 5.;
        shock ~unit:"bp_diff" "CUSTOM_RATE" 25.;
        shock ~unit:"pct_change" "RATE_LIKE_RETURN" 2.;
        shock ~unit:"bp" "CUSTOM_CREDIT" 100.;
      ]
  in
  List.iter2
    (fun (s : Stress.macro_shock) e -> Alcotest.check eps "spec-family" e s.value)
    from_specs [ 5.; 0.0025; 0.02; 0.01 ];
  expect_stress_error "bp on equity"
    (fun () -> norm [ shock ~unit:"bp_diff" "EQ_WORLD" 100. ])
    (fun msg ->
      contains msg "EQ_WORLD" && contains msg "bp_diff"
      && contains msg "return");
  expect_stress_error "vol_pts on rates"
    (fun () -> norm [ shock ~unit:"vol_pts" "RATE_USD_LEVEL" 10. ])
    (fun msg ->
      contains msg "RATE_USD_LEVEL" && contains msg "vol_pts"
      && contains msg "diff");
  expect_stress_error "unknown unit"
    (fun () -> norm [ shock ~unit:"bogus" "EQ_WORLD" 1. ])
    (fun msg -> contains msg "bogus" && contains msg "decimal");
  expect_stress_error "unknown prefix family"
    (fun () -> norm [ shock ~unit:"pct_change" "CUSTOM_FACTOR" 5. ])
    (fun msg -> contains msg "family" && contains msg "CUSTOM_FACTOR")

let test_generate_units () =
  let values =
    [|
      [| 1.; 0.; 0. |];
      [| 0.; 1.; 0. |];
      [| 0.; 0.; 1. |];
      [| 1.; 1.; 1. |];
    |]
  in
  let fp : Factors.factor_panel =
    {
      ids = [| "RATE_USD_LEVEL"; "VOL_EQ_VIX"; "EQ_WORLD" |];
      dates =
        Array.of_list
          (List.map Calendar.of_string
             [ "2024-01-02"; "2024-01-03"; "2024-01-04"; "2024-01-05" ]);
      values;
    }
  in
  let orth = Orthogonalize.orthogonalize fp.ids fp.values in
  let sc : Stress.scenario =
    {
      id = "U";
      label = "U";
      kind = Stress.Hypothetical;
      horizon_days = 1;
      shocks =
        [
          shock ~unit:"bp_diff" "RATE_USD_LEVEL" 100.;
          shock ~unit:"vol_pts" "VOL_EQ_VIX" 10.;
          shock ~unit:"pct_change" "EQ_WORLD" 5.;
        ];
      window = None;
    }
  in
  let gen = Stress.generate orth fp sc in
  Alcotest.check eps9 "generate rate bp" 0.01 gen.dx.(0);
  Alcotest.check eps9 "generate vol pts" 10. gen.dx.(1);
  (* EQ_WORLD is a log-return factor (RIS-21b): pct_change 5 -> log1p(0.05). *)
  Alcotest.check eps9 "generate equity pct" (Float.log1p 0.05) gen.dx.(2);
  let spec_eq_as_vol =
    Factors.spec_of "EQ_WORLD" "vol" (Factors.Diff_series "VOL:X")
      Factors.Diff
  in
  let sc_vol : Stress.scenario =
    {
      sc with
      id = "U_SPEC";
      shocks = [ shock ~unit:"vol_pts" "EQ_WORLD" 10. ];
    }
  in
  let gen_spec =
    Stress.generate ~specs:[ spec_eq_as_vol ] orth fp sc_vol
  in
  Alcotest.check eps9 "generate uses specs" 10. gen_spec.dx.(2)

(* --- c. inclusive historical start --- *)

let test_inclusive_start () =
  let book, inst, state = bond_setup () in
  let dates =
    Array.of_list
      (List.map Calendar.of_string
         [ "2024-08-19"; "2024-08-20"; "2024-08-21"; "2024-08-22" ])
  in
  let nfac = Array.length (ir_names "GOV:DE:EUR") in
  let row v = Array.make nfac v in
  let history = [| row 0.; row 0.01; row 0.; row 0. |] in
  let factors =
    ir_factor_set ~history ~return_dates:dates "GOV:DE:EUR"
  in
  let pricer = Pricing.make_pricer book state factors in
  let v0 = Pricing.base_values pricer in
  let nav = Array.fold_left ( +. ) 0. v0 in
  let w : Config.historical_window =
    { id = "W"; start = dates.(1); end_ = dates.(2); horizon_days = 2 }
  in
  let rows =
    Run.stress_rows pricer book v0 nav factors [ ("GOV-DE", inst) ]
      (stress_config ~historical_windows:[ w ] ())
  in
  let r = find_row rows "W" "pnl" in
  let expected_with = pnl_of pricer nav history.(1) 2 in
  let expected_without = pnl_of pricer nav history.(2) 2 in
  Alcotest.check eps9 "inclusive start includes row" expected_with r.value;
  Alcotest.check Alcotest.bool "differs when excluded" true
    (abs_float (expected_with -. expected_without) > 1e-8);
  Alcotest.check Alcotest.int "historical horizon meta" 2
    (slice_int r "horizon_days")

(* --- d. worst-window start labels --- *)

let test_worst_labels () =
  let book, inst, state = bond_setup () in
  let dates =
    Array.of_list
      (List.map Calendar.of_string
         [ "2024-08-19"; "2024-08-20"; "2024-08-21" ])
  in
  let nfac = Array.length (ir_names "GOV:DE:EUR") in
  let history shock_row =
    Array.init 3 (fun i ->
        let row = Array.make nfac 0. in
        if i = shock_row then Array.fill row 0 nfac 0.1;
        row)
  in
  let run shock_row horizon =
    let factors =
      ir_factor_set ~history:(history shock_row) ~return_dates:dates
        "GOV:DE:EUR"
    in
    let pricer = Pricing.make_pricer book state factors in
    let v0 = Pricing.base_values pricer in
    let nav = Array.fold_left ( +. ) 0. v0 in
    let rows =
      Run.stress_rows pricer book v0 nav factors [ ("GOV-DE", inst) ]
        (stress_config ~worst_window_days:1 ~worst_window_horizon_days:horizon
           ())
    in
    let r = find_row rows "WORST_1D" "pnl" in
    (r, pricer, nav)
  in
  let r2, pricer2, nav2 = run 2 2 in
  Alcotest.check Alcotest.string "worst start >0" (Calendar.to_string dates.(1))
    (slice_string r2 "start");
  Alcotest.check Alcotest.string "worst end >0" (Calendar.to_string dates.(2))
    (slice_string r2 "end");
  Alcotest.check Alcotest.string "worst basis >0" "previous_observation"
    (slice_string r2 "start_basis");
  Alcotest.check Alcotest.int "worst horizon meta" 2
    (slice_int r2 "horizon_days");
  let vec = Array.make nfac 0.1 in
  Alcotest.check eps9 "worst pnl horizon" (pnl_of pricer2 nav2 vec 2)
    r2.value;
  let r0, _, _ = run 0 1 in
  Alcotest.check Alcotest.string "worst start =0" (Calendar.to_string dates.(0))
    (slice_string r0 "start");
  Alcotest.check Alcotest.string "worst end =0" (Calendar.to_string dates.(0))
    (slice_string r0 "end");
  Alcotest.check Alcotest.string "worst basis =0" "first_return_end_date"
    (slice_string r0 "start_basis");
  Alcotest.check Alcotest.int "worst0 horizon meta" 1
    (slice_int r0 "horizon_days")

(* --- e. config JSON defaults and validation --- *)

let expect_invalid_arg name f =
  match
    try
      f ();
      None
    with Invalid_argument msg -> Some msg
  with
  | Some msg ->
      if not (contains msg "horizon") then
        Alcotest.failf "%s: unexpected message %S" name msg
  | None -> Alcotest.failf "%s: expected Invalid_argument" name

let assoc_without key = function
  | `Assoc l -> `Assoc (List.remove_assoc key l)
  | _ -> Alcotest.fail "expected assoc"

let assoc_replace key value = function
  | `Assoc l -> `Assoc ((key, value) :: List.remove_assoc key l)
  | _ -> Alcotest.fail "expected assoc"

let test_config_json () =
  let c = Config.default in
  Alcotest.check Alcotest.int "default worst horizon" 1
    c.Config.worst_window_horizon_days;
  List.iter
    (fun (s : Config.stress_scenario) ->
      Alcotest.check Alcotest.int ("starter " ^ s.id) 1 s.horizon_days)
    c.stress;
  let sc_json =
    `Assoc
      [
        ("id", `String "S");
        ("label", `String "S");
        ("shocks", `List []);
      ]
  in
  let sc = Config.scenario_of_yojson sc_json in
  Alcotest.check Alcotest.int "scenario missing horizon" 1 sc.horizon_days;
  let sc_null =
    Config.scenario_of_yojson (assoc_replace "horizon_days" `Null sc_json)
  in
  Alcotest.check Alcotest.int "scenario null horizon" 1 sc_null.horizon_days;
  let sc5_json = Config.scenario_to_yojson { sc with horizon_days = 5 } in
  (match sc5_json with
  | `Assoc l ->
      Alcotest.check (Alcotest.option Alcotest.int) "scenario emits horizon"
        (Some 5)
        (match List.assoc_opt "horizon_days" l with
        | Some (`Int i) -> Some i
        | _ -> None)
  | _ -> Alcotest.fail "scenario json not assoc");
  Alcotest.check Alcotest.int "scenario roundtrip explicit" 5
    (Config.scenario_of_yojson sc5_json).horizon_days;
  let win_json =
    `Assoc
      [
        ("id", `String "W");
        ("start", `String "2024-01-02");
        ("end", `String "2024-01-05");
      ]
  in
  let w = Config.window_of_yojson win_json in
  Alcotest.check Alcotest.int "window missing horizon" 1 w.horizon_days;
  let w_null =
    Config.window_of_yojson (assoc_replace "horizon_days" `Null win_json)
  in
  Alcotest.check Alcotest.int "window null horizon" 1 w_null.horizon_days;
  let w3_json = Config.window_to_yojson { w with horizon_days = 3 } in
  (match w3_json with
  | `Assoc l ->
      Alcotest.check (Alcotest.option Alcotest.int) "window emits horizon"
        (Some 3)
        (match List.assoc_opt "horizon_days" l with
        | Some (`Int i) -> Some i
        | _ -> None)
  | _ -> Alcotest.fail "window json not assoc");
  Alcotest.check Alcotest.int "window roundtrip explicit" 3
    (Config.window_of_yojson w3_json).horizon_days;
  let cfg_json = Config.to_yojson c in
  let cfg_missing = Config.of_yojson (assoc_without "worst_window_horizon_days" cfg_json) in
  Alcotest.check Alcotest.int "config missing worst horizon" 1
    cfg_missing.worst_window_horizon_days;
  let cfg_null =
    Config.of_yojson
      (assoc_replace "worst_window_horizon_days" `Null cfg_json)
  in
  Alcotest.check Alcotest.int "config null worst horizon" 1
    cfg_null.worst_window_horizon_days;
  let zero_cfg =
    {
      c with
      stress =
        [
          {
            Config.id = "Z";
            label = "Z";
            shocks = [];
            horizon_days = 0;
          };
        ];
      historical_windows =
        [
          {
            Config.id = "W0";
            start = Calendar.of_string "2024-01-02";
            end_ = Calendar.of_string "2024-01-05";
            horizon_days = 0;
          };
        ];
      worst_window_horizon_days = 0;
    }
  in
  Config.validate zero_cfg;
  let explicit_cfg =
    {
      c with
      stress =
        [
          {
            Config.id = "S5";
            label = "S5";
            shocks = [];
            horizon_days = 5;
          };
        ];
      historical_windows =
        [
          {
            Config.id = "W3";
            start = Calendar.of_string "2024-01-02";
            end_ = Calendar.of_string "2024-01-05";
            horizon_days = 3;
          };
        ];
      worst_window_horizon_days = 2;
    }
  in
  let back = Config.of_yojson (Config.to_yojson explicit_cfg) in
  Alcotest.check Alcotest.int "cfg stress horizon -" 5
    (List.hd back.stress).horizon_days;
  Alcotest.check Alcotest.int "cfg window horizon -" 3
    (List.hd back.historical_windows).horizon_days;
  Alcotest.check Alcotest.int "cfg worst horizon -" 2
    back.worst_window_horizon_days;
  expect_invalid_arg "negative stress horizon" (fun () ->
      Config.validate
        {
          c with
          stress = [ { sc with horizon_days = -1 } ];
        });
  expect_invalid_arg "negative window horizon" (fun () ->
      Config.validate
        {
          c with
          historical_windows = [ { w with horizon_days = -1 } ];
        });
  expect_invalid_arg "negative worst horizon" (fun () ->
      Config.validate { c with worst_window_horizon_days = -1 })

let () =
  Alcotest.run "risk-ai-ris18"
    [
      ( "stress-correctness",
        [
          Alcotest.test_case "ageing" `Quick test_ageing;
          Alcotest.test_case "macro-ageing" `Quick test_macro_ageing;
          Alcotest.test_case "units" `Quick test_units;
          Alcotest.test_case "generate-units" `Quick test_generate_units;
          Alcotest.test_case "inclusive-start" `Quick test_inclusive_start;
          Alcotest.test_case "worst-labels" `Quick test_worst_labels;
          Alcotest.test_case "config-json" `Quick test_config_json;
        ] );
    ]

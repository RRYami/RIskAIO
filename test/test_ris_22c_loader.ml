(** RIS-22c tests: pure DB stress scenario loader (D6/D7/D12). Covers unit
    normalisation, approved/latest-version selection, draft opt-in, kind and
    horizon rejection, and horizon ageing of DB-loaded hypotheticals. No
    fixtures or database required. *)

open Risk_core
open Risk_engine

let eps = Alcotest.float 1e-12
let eps9 = Alcotest.float 1e-9

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let def ?(label = "") ?(narrative = "") ?(kind = "hypothetical")
    ?(horizon_days = 1) ?(status = "approved") scenario_id version =
  Stress.
    {
      scenario_id;
      version;
      label =
        (if label = "" then Printf.sprintf "%s v%d" scenario_id version
         else label);
      narrative;
      kind;
      horizon_days;
      status;
    }

let shock ?(factor_spec_version = "v1") ?(unit = "decimal") scenario_id version
    factor_id shock_value =
  Stress.
    { scenario_id; version; factor_id; factor_spec_version; shock_value; unit }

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

let find_scenario scenarios id =
  List.find (fun (s : Stress.scenario) -> String.equal s.id id) scenarios

let find_shock (sc : Stress.scenario) factor_id =
  List.find
    (fun (s : Stress.macro_shock) -> String.equal s.factor_id factor_id)
    sc.shocks

(* --- a. D7 unit conversion through scenario_of_rows --- *)

let test_units () =
  let defs = [ def ~label:"Units" ~horizon_days:2 "UNITS" 1 ] in
  let shocks =
    [
      shock ~unit:"bp_diff" "UNITS" 1 "RATE_USD_LEVEL" 100.;
      shock ~unit:"bp" "UNITS" 1 "CRED_IG" 50.;
      shock ~unit:"vol_pts" "UNITS" 1 "VOL_EQ_VIX" 10.;
      shock ~unit:"points" "UNITS" 1 "VOL_RATES" 3.;
      shock ~unit:"pct" "UNITS" 1 "EQ_WORLD" 5.;
      shock ~unit:"pct_change" "UNITS" 1 "FX_EUR_BASKET" (-2.);
      shock ~unit:"log_return" "UNITS" 1 "EQ_US" 0.03;
      shock ~unit:"simple_return" "UNITS" 1 "CMD_OIL" 0.04;
      shock ~unit:"factor_units" "UNITS" 1 "UNKNOWN_X" 7.;
    ]
  in
  let scenarios = Stress.scenario_of_rows defs shocks in
  Alcotest.check Alcotest.int "one scenario" 1 (List.length scenarios);
  let sc = List.hd scenarios in
  Alcotest.check Alcotest.string "id" "UNITS" sc.Stress.id;
  Alcotest.check Alcotest.string "label" "Units" sc.Stress.label;
  Alcotest.check Alcotest.int "horizon" 2 sc.Stress.horizon_days;
  Alcotest.check Alcotest.bool "hypothetical" true
    (sc.Stress.kind = Stress.Hypothetical);
  (match sc.Stress.window with
  | None -> ()
  | Some _ -> Alcotest.fail "DB hypothetical must not carry a window");
  List.iter
    (fun (s : Stress.macro_shock) ->
      Alcotest.check Alcotest.string "normalised unit" "decimal" s.unit)
    sc.Stress.shocks;
  List.iter
    (fun (fid, expected) ->
      Alcotest.check eps ("normalised " ^ fid) expected
        (find_shock sc fid).Stress.value)
    [
      ("RATE_USD_LEVEL", 0.01);
      ("CRED_IG", 0.005);
      ("VOL_EQ_VIX", 10.);
      ("VOL_RATES", 3.);
      (* EQ_*/FX_*_BASKET/CMD_OIL are log-return factors (RIS-21b), so pct and
         simple_return shocks are converted with log1p. *)
      ("EQ_WORLD", Float.log1p 0.05);
      ("FX_EUR_BASKET", Float.log1p (-0.02));
      ("EQ_US", 0.03);
      ("CMD_OIL", Float.log1p 0.04);
      ("UNKNOWN_X", 7.);
    ];
  expect_stress_error "bp on equity"
    (fun () ->
      Stress.scenario_of_rows defs
        [ shock ~unit:"bp_diff" "UNITS" 1 "EQ_WORLD" 100. ])
    (fun msg -> contains msg "EQ_WORLD" && contains msg "bp_diff");
  expect_stress_error "unknown unit"
    (fun () ->
      Stress.scenario_of_rows defs
        [ shock ~unit:"furlongs" "UNITS" 1 "EQ_WORLD" 1. ])
    (fun msg -> contains msg "furlongs")

(* --- b. approved/latest-version selection + draft opt-in --- *)

let test_status_versions () =
  let defs =
    [
      def ~label:"A v1" "SC_A" 1;
      def ~label:"A v2" ~horizon_days:3 "SC_A" 2;
      def ~label:"A v3 draft" ~horizon_days:7 ~status:"draft" "SC_A" 3;
      def ~label:"B v1" ~horizon_days:1 "SC_B" 1;
      def ~label:"B v2 draft" ~horizon_days:4 ~status:"draft" "SC_B" 2;
      def ~label:"Draft only" ~status:"draft" "SC_DRAFT" 1;
    ]
  in
  let shocks =
    [
      shock ~unit:"bp_diff" "SC_A" 1 "RATE_USD_LEVEL" 50.;
      shock ~unit:"bp_diff" "SC_A" 2 "RATE_USD_LEVEL" 100.;
      shock ~unit:"bp_diff" "SC_A" 3 "RATE_USD_LEVEL" 250.;
      shock ~unit:"pct" "SC_B" 1 "EQ_WORLD" 1.;
      shock ~unit:"pct" "SC_B" 2 "EQ_WORLD" 9.;
      shock ~unit:"pct" "SC_DRAFT" 1 "EQ_WORLD" 2.;
    ]
  in
  let scenarios = Stress.scenario_of_rows defs shocks in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "default ids" [ "SC_A"; "SC_B" ]
    (List.map (fun (s : Stress.scenario) -> s.id) scenarios);
  let a = find_scenario scenarios "SC_A" in
  Alcotest.check Alcotest.string "A uses latest approved" "A v2" a.Stress.label;
  Alcotest.check Alcotest.int "A latest approved horizon" 3
    a.Stress.horizon_days;
  Alcotest.check Alcotest.int "A one shock" 1 (List.length a.Stress.shocks);
  Alcotest.check eps "A latest approved value" 0.01
    (find_shock a "RATE_USD_LEVEL").Stress.value;
  let b = find_scenario scenarios "SC_B" in
  Alcotest.check Alcotest.string "B falls back to approved v1" "B v1"
    b.Stress.label;
  Alcotest.check Alcotest.int "B approved horizon" 1 b.Stress.horizon_days;
  (* EQ_WORLD is a log-return factor (RIS-21b): pct 1 -> log1p(0.01). *)
  Alcotest.check eps "B approved value" (Float.log1p 0.01)
    (find_shock b "EQ_WORLD").Stress.value;
  let with_drafts = Stress.scenario_of_rows ~include_drafts:true defs shocks in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "include_drafts ids"
    [ "SC_A"; "SC_B"; "SC_DRAFT" ]
    (List.map (fun (s : Stress.scenario) -> s.id) with_drafts);
  let a_draft = find_scenario with_drafts "SC_A" in
  Alcotest.check Alcotest.string "A draft latest" "A v3 draft"
    a_draft.Stress.label;
  Alcotest.check Alcotest.int "A draft horizon" 7 a_draft.Stress.horizon_days;
  Alcotest.check eps "A draft value" 0.025
    (find_shock a_draft "RATE_USD_LEVEL").Stress.value;
  let b_draft = find_scenario with_drafts "SC_B" in
  Alcotest.check Alcotest.string "B draft latest" "B v2 draft"
    b_draft.Stress.label;
  Alcotest.check eps "B draft value" (Float.log1p 0.09)
    (find_shock b_draft "EQ_WORLD").Stress.value;
  let draft_only = find_scenario with_drafts "SC_DRAFT" in
  Alcotest.check Alcotest.int "draft-only horizon" 1
    draft_only.Stress.horizon_days

(* --- c. rejected kinds and horizons --- *)

let test_reject_kinds () =
  List.iter
    (fun (kind, id) ->
      let defs = [ def ~kind id 1 ] in
      expect_stress_error ("kind " ^ kind)
        (fun () -> Stress.scenario_of_rows defs [])
        (fun msg -> contains msg id && contains msg kind))
    [
      ("historical", "KIND_HIST");
      ("reverse", "KIND_REV");
      ("weather", "KIND_UNKNOWN");
    ]

let test_reject_horizons () =
  List.iter
    (fun h ->
      let defs = [ def ~horizon_days:h "HORIZON_BAD" 1 ] in
      expect_stress_error
        ("horizon " ^ string_of_int h)
        (fun () -> Stress.scenario_of_rows defs [])
        (fun msg -> contains msg "HORIZON_BAD" && contains msg "horizon_days"))
    [ 0; -2 ]

(* --- d. DB-loaded hypotheticals age by their horizon_days (D6) --- *)

let money s = Money.decimal_of_string s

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

let ir_factor_set curve_id =
  let names = ir_names curve_id in
  let index = Array.to_list (Array.mapi (fun i name -> (name, i)) names) in
  { Market.names; index; history = [||]; return_dates = [||] }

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
    Pricing.build_book
      [ holding "GOV-DE" "10" ]
      [ ("GOV-DE", inst) ]
      state "EUR" None
  in
  (book, state)

let find_row rows key measure =
  List.find
    (fun (r : Run.result_row) ->
      String.equal r.view "stress"
      && r.key = Some key
      && String.equal r.measure measure)
    rows

let slice_int (r : Run.result_row) key =
  match List.assoc_opt key r.slice with
  | Some (`Int i) -> i
  | _ -> Alcotest.failf "missing int slice %s" key

let test_horizon_ageing () =
  let defs =
    [
      def ~label:"DB one day" ~horizon_days:1 "DB_H1" 1;
      def ~label:"DB five days" ~horizon_days:5 "DB_H5" 1;
    ]
  in
  let scenarios = Stress.scenario_of_rows defs [] in
  List.iter
    (fun (s : Stress.scenario) ->
      Alcotest.check Alcotest.bool "hypothetical kind" true
        (s.kind = Stress.Hypothetical))
    scenarios;
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "loaded horizons" [ 1; 5 ]
    (List.map (fun (s : Stress.scenario) -> s.horizon_days) scenarios);
  let book, state = bond_setup () in
  let factors = ir_factor_set "GOV:DE:EUR" in
  let pricer = Pricing.make_pricer book state factors in
  let v0 = Pricing.base_values pricer in
  let nav = Array.fold_left ( +. ) 0. v0 in
  let values = [| [| 1.; 1. |]; [| 0.; 1. |]; [| -1.; 0. |]; [| 0.; -2. |] |] in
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
  let model : Stress_model.model = { orth; lambda = 0.; fits = [] } in
  let macro : Run.macro_stress =
    {
      model;
      factor_panel = fp;
      specs = [];
      hierarchy_version = "H1";
      data_vintage = "test";
      cv_scheme = "expanding-window";
    }
  in
  let rows = Run.macro_stress_rows pricer book v0 nav factors macro scenarios in
  let zero = Array.make (Market.size factors) 0. in
  let expected h =
    Array.fold_left ( +. ) 0.
      (Pricing.values pricer [| zero |] ~horizon_days:h ()).(0)
    -. nav
  in
  let check id h =
    let row = find_row rows id "pnl" in
    Alcotest.check Alcotest.int ("horizon meta " ^ id) h
      (slice_int row "horizon_days");
    Alcotest.check eps9 ("aged pnl " ^ id) (expected h) row.value;
    Alcotest.check Alcotest.bool
      ("differs from instant " ^ id)
      true
      (abs_float (row.value -. expected 0) > 1e-10)
  in
  check "DB_H1" 1;
  check "DB_H5" 5;
  Alcotest.check Alcotest.bool "1d vs 5d differ" true
    (abs_float
       ((find_row rows "DB_H1" "pnl").value
      -. (find_row rows "DB_H5" "pnl").value)
    > 1e-10)

let () =
  Alcotest.run "risk-ai-ris22c-loader"
    [
      ("units", [ Alcotest.test_case "d7-unit-conversions" `Quick test_units ]);
      ( "status-versions",
        [
          Alcotest.test_case "approved-latest-draft-opt-in" `Quick
            test_status_versions;
        ] );
      ( "kinds",
        [
          Alcotest.test_case "historical-reverse-unknown" `Quick
            test_reject_kinds;
        ] );
      ( "horizon",
        [
          Alcotest.test_case "reject-below-one" `Quick test_reject_horizons;
          Alcotest.test_case "db-hypothetical-ageing" `Quick test_horizon_ageing;
        ] );
    ]

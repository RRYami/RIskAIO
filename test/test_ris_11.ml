(** RIS-11 tests: curve-name resolution policy (CP1) on Gold and legacy bundles,
    stored discount curves, macro credit benchmarks, diagnostics and resolve
    properties. *)

open Risk_core
open Risk_engine

let as_of = Calendar.of_string "2026-09-22"
let money s = Money.decimal_of_string s

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let curve_grid ?(date = as_of) curve_id base =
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

let gold_curves ?(date = as_of) () =
  curve_grid ~date "GOV:EA:EUR" 0.02
  @ curve_grid ~date "GOV:EA_AAA:EUR" 0.019
  @ curve_grid ~date "GOV:US:USD" 0.035
  @ curve_grid ~date "GOV:GB:GBP" 0.03

let bundle_with_curves ?(date = as_of) curves : Marketdata.bundle =
  {
    prices =
      [
        {
          Marketdata.instrument_id = "EQ-EUR";
          date;
          close = money "100.00";
          currency = "EUR";
        };
        {
          Marketdata.instrument_id = "EQ-GBP";
          date;
          close = money "100.00";
          currency = "GBP";
        };
      ];
    fx =
      [
        { Marketdata.date; currency = "EUR"; rate_to_eur = money "1.0" };
        { Marketdata.date; currency = "USD"; rate_to_eur = money "0.92" };
        { Marketdata.date; currency = "GBP"; rate_to_eur = money "1.17" };
      ];
    curves;
    vols =
      [
        { Marketdata.instrument_id = "EQ-EUR"; atm_vol_30d = 0.25 };
        { Marketdata.instrument_id = "EQ-GBP"; atm_vol_30d = 0.25 };
      ];
    spreads = [];
    dividends =
      [
        { Marketdata.instrument_id = "EQ-EUR"; dividend_yield = 0.01 };
        { Marketdata.instrument_id = "EQ-GBP"; dividend_yield = 0.01 };
      ];
  }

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

let gov_terms country =
  [
    ("maturity", `String "2035-06-15");
    ("coupon_rate", `Float 0.025);
    ("coupon_frequency", `Int 1);
    ("country", `String country);
    ("issuer", `String ("GOV " ^ country));
    ("issuer_rating", `String "AAA");
    ("bond_rating", `String "AAA");
    ("par_value", `Float 100.0);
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
    ("par_value", `Float 100.0);
    ("issue_date", `String "2020-03-01");
  ]

let future_terms underlying =
  [
    ("underlying_instrument_id", `String underlying);
    ("multiplier", `Float 10.0);
    ("expiry", `String "2027-12-18");
  ]

let option_terms underlying =
  [
    ("underlying_instrument_id", `String underlying);
    ("strike", `Float 100.0);
    ("expiry", `String "2027-06-18");
    ("call_put", `String "CALL");
    ("style", `String "AMERICAN");
    ("multiplier", `Float 100.0);
  ]

let fx_forward_terms () =
  [
    ("buy_currency", `String "EUR");
    ("sell_currency", `String "USD");
    ("buy_notional", `String "1000000.00");
    ("sell_notional", `String "900000.00");
    ("settlement_date", `String "2027-03-17");
  ]

let all_instruments () =
  [
    ("GOV-DE", instrument "GOV-DE" Refdata.Gov_bond "EUR" (gov_terms "DE"));
    ( "GOV-EA-AAA",
      instrument "GOV-EA-AAA" Refdata.Gov_bond "EUR" (gov_terms "EA_AAA") );
    ("GOV-US", instrument "GOV-US" Refdata.Gov_bond "USD" (gov_terms "US"));
    ("EQ-EUR", instrument "EQ-EUR" Refdata.Equity "EUR" []);
    ( "OPT-EUR",
      instrument "OPT-EUR" Refdata.Listed_option "EUR" (option_terms "EQ-EUR")
    );
    ( "FUT-EUR",
      instrument "FUT-EUR" Refdata.Future "EUR" (future_terms "EQ-EUR") );
    ( "FXF-EURUSD-1",
      instrument "FXF-EURUSD-1" Refdata.Fx_forward "EUR" (fx_forward_terms ())
    );
  ]

let select ids all = List.filter (fun (k, _) -> List.mem k ids) all

let build_book_from ~curves instruments holdings =
  let state = Market.market_state (bundle_with_curves curves) as_of in
  Pricing.build_book holdings instruments state "EUR" None

let gold_holdings_and_instruments () =
  let ids =
    [ "GOV-DE"; "GOV-EA-AAA"; "GOV-US"; "OPT-EUR"; "FUT-EUR"; "FXF-EURUSD-1" ]
  in
  let instruments = select ("EQ-EUR" :: ids) (all_instruments ()) in
  let holdings = List.map (fun iid -> holding iid "1") ids in
  (instruments, holdings)

let gold_book () =
  let instruments, holdings = gold_holdings_and_instruments () in
  try build_book_from ~curves:(gold_curves ()) instruments holdings
  with Pricing.Book_error ps ->
    Alcotest.fail ("gold book failed: " ^ String.concat " | " ps)

let expect_book_error f =
  try
    ignore (f ());
    Alcotest.fail "expected Book_error"
  with Pricing.Book_error problems -> String.concat " | " problems

(* 1. Gold-profile book builds cleanly and only references Gold curves. *)
let test_gold_book () =
  let book = gold_book () in
  let expected =
    List.sort String.compare [ "GOV:EA:EUR"; "GOV:EA_AAA:EUR"; "GOV:US:USD" ]
  in
  let got = Pricing.curve_ids book in
  Alcotest.check (Alcotest.list Alcotest.string) "gold-curve-ids" expected got;
  List.iter
    (fun cid ->
      if cid = "SWAP:EUR" || cid = "GOV:DE:EUR" then
        Alcotest.failf "forbidden legacy curve id %s used" cid;
      if
        not
          (List.mem cid
             [ "GOV:EA:EUR"; "GOV:EA_AAA:EUR"; "GOV:US:USD"; "GOV:GB:GBP" ])
      then Alcotest.failf "non-Gold curve id %s used" cid)
    got

(* 2. Exact per-instrument resolution checks. *)
let test_exact_resolution () =
  let book = gold_book () in
  let resolutions = Pricing.curve_resolutions book in
  let got k = List.assoc_opt k resolutions in
  let check k expected =
    Alcotest.check (Alcotest.option Alcotest.string) k (Some expected) (got k)
  in
  check "GOV-DE" "GOV:EA:EUR";
  check "GOV-EA-AAA" "GOV:EA_AAA:EUR";
  check "GOV-US" "GOV:US:USD";
  check "OPT-EUR" "GOV:EA_AAA:EUR";
  check "FUT-EUR" "GOV:EA_AAA:EUR";
  check "FXF-EURUSD-1:buy" "GOV:EA_AAA:EUR";
  check "FXF-EURUSD-1:sell" "GOV:US:USD";
  (match book.Pricing.options with
  | [ (o : Pricing.option_spec) ] ->
      Alcotest.check Alcotest.string "option-stored" "GOV:EA_AAA:EUR"
        o.Pricing.discount_curve
  | _ -> Alcotest.fail "expected one option");
  (match book.Pricing.futures with
  | [ (f : Pricing.future_spec) ] ->
      Alcotest.check Alcotest.string "future-stored" "GOV:EA_AAA:EUR"
        f.Pricing.discount_curve
  | _ -> Alcotest.fail "expected one future");
  match book.Pricing.fx_forwards with
  | [ (fwd : Pricing.fx_forward_spec) ] ->
      Alcotest.check Alcotest.string "fx-buy" "GOV:EA_AAA:EUR"
        fwd.Pricing.buy_curve;
      Alcotest.check Alcotest.string "fx-sell" "GOV:US:USD"
        fwd.Pricing.sell_curve
  | _ -> Alcotest.fail "expected one FX forward"

(* 3. Fallback chain for EUR derivatives. *)
let test_fallback_chain () =
  let instruments =
    select [ "EQ-EUR"; "OPT-EUR"; "FUT-EUR" ] (all_instruments ())
  in
  let holdings = [ holding "OPT-EUR" "1"; holding "FUT-EUR" "1" ] in
  let curves_ea =
    curve_grid "GOV:EA:EUR" 0.02 @ curve_grid "GOV:US:USD" 0.035
  in
  let book = build_book_from ~curves:curves_ea instruments holdings in
  (match book.Pricing.options with
  | [ (o : Pricing.option_spec) ] ->
      Alcotest.check Alcotest.string "option-fallback" "GOV:EA:EUR"
        o.Pricing.discount_curve
  | _ -> Alcotest.fail "expected one option");
  (match book.Pricing.futures with
  | [ (f : Pricing.future_spec) ] ->
      Alcotest.check Alcotest.string "future-fallback" "GOV:EA:EUR"
        f.Pricing.discount_curve
  | _ -> Alcotest.fail "expected one future");
  let msg =
    expect_book_error (fun () ->
        build_book_from
          ~curves:(curve_grid "GOV:US:USD" 0.035)
          instruments holdings)
  in
  Alcotest.check Alcotest.bool "lists-candidates" true
    (contains msg "tried SWAP:EUR, EUR, GOV:EA_AAA:EUR, GOV:EA:EUR")

(* 4. Unmapped currency fails loudly on Gold bundle. *)
let test_unmapped_gbp () =
  let gbp_under = instrument "EQ-GBP" Refdata.Equity "GBP" [] in
  let gbp_future =
    instrument "FUT-GBP" Refdata.Future "GBP" (future_terms "EQ-GBP")
  in
  let msg =
    expect_book_error (fun () ->
        build_book_from ~curves:(gold_curves ())
          [ ("EQ-GBP", gbp_under); ("FUT-GBP", gbp_future) ]
          [ holding "FUT-GBP" "1" ])
  in
  Alcotest.check Alcotest.bool "lists-gbp-candidates" true
    (contains msg "tried SWAP:GBP, GBP")

(* 5. Legacy bare key ordering (D2). *)
let test_bare_key_order () =
  let instruments =
    select [ "EQ-EUR"; "OPT-EUR"; "FUT-EUR" ] (all_instruments ())
  in
  let holdings = [ holding "OPT-EUR" "1"; holding "FUT-EUR" "1" ] in
  let bare_curves =
    curve_grid "EUR" 0.02
    @ curve_grid "GOV:EA_AAA:EUR" 0.019
    @ curve_grid "GOV:EA:EUR" 0.02
  in
  let bare_book = build_book_from ~curves:bare_curves instruments holdings in
  let check_book label expected book =
    (match book.Pricing.options with
    | [ (o : Pricing.option_spec) ] ->
        Alcotest.check Alcotest.string (label ^ "-option") expected
          o.Pricing.discount_curve
    | _ -> Alcotest.fail "expected one option");
    match book.Pricing.futures with
    | [ (f : Pricing.future_spec) ] ->
        Alcotest.check Alcotest.string (label ^ "-future") expected
          f.Pricing.discount_curve
    | _ -> Alcotest.fail "expected one future"
  in
  check_book "bare-before-gov" "EUR" bare_book;
  let gov_curves =
    curve_grid "GOV:EA_AAA:EUR" 0.019 @ curve_grid "GOV:EA:EUR" 0.02
  in
  let gov_book = build_book_from ~curves:gov_curves instruments holdings in
  check_book "aaa-before-ea" "GOV:EA_AAA:EUR" gov_book

let macro_fit_case ~include_benchmark =
  let start = Calendar.of_string "2024-01-02" in
  let dates = Array.init 40 (fun i -> Calendar.add_business_days start i) in
  let as_of_m = dates.(Array.length dates - 1) in
  let curve_rows cid base slope =
    Array.to_list dates
    |> List.mapi (fun i date ->
           List.map
             (fun (tenor, yrs) ->
               {
                 Marketdata.date;
                 curve_id = cid;
                 tenor;
                 tenor_years = yrs;
                 zero_rate = base +. (0.001 *. yrs) +. (slope *. float_of_int i);
               })
             Marketdata.tenors)
    |> List.concat
  in
  let curves =
    curve_rows "ISSUER:US energy co 0:USD" 0.045 0.0002
    @ if include_benchmark then curve_rows "GOV:US:USD" 0.03 0.0 else []
  in
  let fx =
    Array.to_list dates
    |> List.map (fun date ->
           { Marketdata.date; currency = "USD"; rate_to_eur = money "0.92" })
  in
  let bundle : Marketdata.bundle =
    {
      prices =
        [
          {
            Marketdata.instrument_id = "DUMMY";
            date = as_of_m;
            close = money "100.00";
            currency = "USD";
          };
        ];
      fx;
      curves;
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  let corp = instrument "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let state = Market.market_state bundle as_of_m in
  let book =
    Pricing.build_book [ holding "C1" "5" ] [ ("C1", corp) ] state "USD" None
  in
  let fp : Factors.factor_panel =
    Factors.
      {
        ids = [| "F1" |];
        dates;
        values = Array.make_matrix (Array.length dates) 1 0.;
      }
  in
  (bundle, book, fp)

(* 6. Corporate credit benchmark resolution (D4) + macro_fit Gold bundle. *)
let test_credit_benchmark () =
  let config : Curve_policy.config =
    { credit_benchmarks = [ ("USD", [ "BAMLC0A0CM:USD" ]) ] }
  in
  let candidates =
    Curve_policy.candidates ~config Curve_policy.Corp_credit_benchmark
      ~ccy:"USD" ~country:"" ~rating:""
  in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "credit-candidates"
    [ "BAMLC0A0CM:USD"; "SWAP:USD"; "USD"; "GOV:US:USD" ]
    candidates;
  Alcotest.check
    (Alcotest.option Alcotest.string)
    "benchmark-present" (Some "BAMLC0A0CM:USD")
    (Curve_policy.resolve
       [ ("BAMLC0A0CM:USD", ()); ("GOV:US:USD", ()) ]
       candidates);
  Alcotest.check
    (Alcotest.option Alcotest.string)
    "benchmark-fallback" (Some "GOV:US:USD")
    (Curve_policy.resolve [ ("GOV:US:USD", ()) ] candidates);
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "gov-eur-candidates"
    [ "GOV:DE:EUR"; "GOV:EA:EUR" ]
    (Curve_policy.candidates Curve_policy.Gov_bond_curve ~ccy:"EUR"
       ~country:"DE" ~rating:"AAA");
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "gov-us-dedup" [ "GOV:US:USD" ]
    (Curve_policy.candidates Curve_policy.Gov_bond_curve ~ccy:"USD"
       ~country:"US" ~rating:"AA");
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "rf-eur-candidates"
    [ "SWAP:EUR"; "EUR"; "GOV:EA_AAA:EUR"; "GOV:EA:EUR" ]
    (Curve_policy.candidates Curve_policy.Risk_free_proxy ~ccy:"EUR" ~country:""
       ~rating:"");
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "rf-other-candidates" [ "SWAP:JPY"; "JPY" ]
    (Curve_policy.candidates Curve_policy.Risk_free_proxy ~ccy:"JPY" ~country:""
       ~rating:"");
  Alcotest.check Alcotest.string "sanitize" "A-B"
    (Curve_policy.sanitize " A:B ");
  Alcotest.check Alcotest.string "format-missing"
    "no risk-free curve for EUR (tried SWAP:EUR, EUR, GOV:EA_AAA:EUR, \
     GOV:EA:EUR)"
    (Curve_policy.format_missing ~role_label:"risk-free" ~ccy:"EUR"
       ~candidates:[ "SWAP:EUR"; "EUR"; "GOV:EA_AAA:EUR"; "GOV:EA:EUR" ]);
  let bundle, book, fp = macro_fit_case ~include_benchmark:true in
  let fp', targets = Macro_fit.build_targets bundle book fp in
  let credit =
    List.find_opt
      (fun (t : Stress_model.target) ->
        t.kind = Stress_model.Credit_curve && t.id = "ISSUER:US energy co 0:USD")
      targets
  in
  (match credit with
  | Some t ->
      Alcotest.check Alcotest.int "credit-len" 39 (Array.length t.y);
      Alcotest.check (Alcotest.float 1e-12) "credit-slope" 0.0002 t.y.(0)
  | None -> Alcotest.fail "missing Gold credit target");
  Alcotest.check Alcotest.int "aligned-len" 39 (Array.length fp'.dates);
  let bundle0, book0, fp0 = macro_fit_case ~include_benchmark:false in
  let msg =
    try
      ignore (Macro_fit.build_targets bundle0 book0 fp0);
      Alcotest.fail "expected Macro_fit_error"
    with Macro_fit.Macro_fit_error msg -> msg
  in
  Alcotest.check Alcotest.bool "macro-missing-lists-candidates" true
    (contains msg "tried SWAP:USD, USD, GOV:US:USD")

(* 7. Hypothetical rates shock matches the EUR suffix on GOV:EA:EUR. *)
let test_hypothetical_rates () =
  let names = [| "IR:GOV:EA:EUR:1Y"; "IR:GOV:US:USD:1Y" |] in
  let factors : Market.factor_set =
    {
      names;
      index = [ ("IR:GOV:EA:EUR:1Y", 0); ("IR:GOV:US:USD:1Y", 1) ];
      history = [||];
      return_dates = [||];
    }
  in
  let book : Pricing.book =
    {
      positions = [];
      base_currency = "EUR";
      linear = [];
      futures = [];
      options = [];
      bonds = [];
      cash = [];
      fx_forwards = [];
    }
  in
  let sc : Config.stress_scenario =
    {
      id = "EUR_RATES_UP";
      label = "EUR rates +100bp";
      shocks =
        [
          {
            Config.kind = Config.Rates;
            size = 100.;
            scope = Config.Currency;
            target = Some "EUR";
          };
        ];
      horizon_days = 1;
    }
  in
  let vec, vol_shift = Run.hypothetical sc factors [] book in
  Alcotest.check (Alcotest.float 1e-12) "eur-ir-shock" 0.01 vec.(0);
  Alcotest.check (Alcotest.float 1e-12) "usd-untouched" 0. vec.(1);
  Alcotest.check Alcotest.int "no-vol-shift" 0 (List.length vol_shift)

(* 8. Run diagnostics carry policy version and curve resolutions. *)
let test_run_diagnostics () =
  let n = 260 in
  let start = Calendar.of_string "2025-01-02" in
  let dates = Array.init n (fun i -> Calendar.add_business_days start i) in
  let last = dates.(n - 1) in
  let curves =
    Array.to_list dates
    |> List.mapi (fun i date ->
           List.map
             (fun (tenor, yrs) ->
               {
                 Marketdata.date;
                 curve_id = "GOV:EA:EUR";
                 tenor;
                 tenor_years = yrs;
                 zero_rate =
                   0.02 +. (0.0005 *. yrs)
                   +. 0.0001
                      *. Float.sin ((float_of_int i *. 0.3) +. (0.1 *. yrs));
               })
             Marketdata.tenors)
    |> List.concat
  in
  let bundle : Marketdata.bundle =
    {
      prices =
        [
          {
            Marketdata.instrument_id = "DUMMY";
            date = last;
            close = money "100.00";
            currency = "EUR";
          };
        ];
      fx =
        [
          {
            Marketdata.date = last;
            currency = "EUR";
            rate_to_eur = money "1.0";
          };
        ];
      curves;
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  let bond = instrument "GOV-DE" Refdata.Gov_bond "EUR" (gov_terms "DE") in
  let inputs : Run.engine_inputs =
    {
      holdings = [ holding "GOV-DE" "10" ];
      instruments = [ ("GOV-DE", bond) ];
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
      historical_windows = [];
      worst_window_days = 0;
      curve_pcs = 0;
      vol_pcs = 0;
      method_ = Config.Historical;
    }
  in
  let res = Run.run_engine inputs config () in
  (match List.assoc_opt "curve_policy_version" res.Run.diagnostics with
  | Some (`String s) -> Alcotest.check Alcotest.string "policy-version" "CP1" s
  | _ -> Alcotest.fail "missing curve_policy_version diagnostic");
  match List.assoc_opt "curve_resolution" res.Run.diagnostics with
  | Some (`Assoc entries) ->
      let got =
        match List.assoc_opt "GOV-DE" entries with
        | Some (`String s) -> Some s
        | _ -> None
      in
      Alcotest.check
        (Alcotest.option Alcotest.string)
        "diagnostic-resolution" (Some "GOV:EA:EUR") got
  | _ -> Alcotest.fail "missing curve_resolution diagnostic"

(* 9. Resolve is deterministic and never returns an absent id. *)
let test_resolve_property () =
  let config : Curve_policy.config =
    { credit_benchmarks = [ ("USD", [ "BAMLC0A0CM:USD"; "GOV:US:USD" ]) ] }
  in
  let candidate_lists =
    [
      Curve_policy.candidates Curve_policy.Gov_bond_curve ~ccy:"EUR"
        ~country:"DE" ~rating:"AAA";
      Curve_policy.candidates Curve_policy.Gov_bond_curve ~ccy:"EUR"
        ~country:"EA_AAA" ~rating:"AAA";
      Curve_policy.candidates Curve_policy.Gov_bond_curve ~ccy:"USD"
        ~country:"US" ~rating:"AA";
      Curve_policy.candidates Curve_policy.Gov_bond_curve ~ccy:"GBP"
        ~country:"GB" ~rating:"AA";
      Curve_policy.candidates Curve_policy.Risk_free_proxy ~ccy:"EUR"
        ~country:"" ~rating:"";
      Curve_policy.candidates Curve_policy.Risk_free_proxy ~ccy:"USD"
        ~country:"" ~rating:"";
      Curve_policy.candidates Curve_policy.Risk_free_proxy ~ccy:"JPY"
        ~country:"" ~rating:"";
      Curve_policy.candidates ~config Curve_policy.Corp_credit_benchmark
        ~ccy:"USD" ~country:"" ~rating:"";
    ]
  in
  let all_ids = List.sort_uniq String.compare (List.concat candidate_lists) in
  let tables =
    ([] :: List.map (fun id -> [ (id, ()) ]) all_ids)
    @ [
        List.map (fun id -> (id, ())) all_ids;
        [
          ("SWAP:EUR", ());
          ("GOV:EA:EUR", ());
          ("BAMLC0A0CM:USD", ());
          ("GOV:US:USD", ());
        ];
      ]
  in
  List.iter
    (fun cands ->
      List.iter
        (fun table ->
          let r1 = Curve_policy.resolve table cands in
          let r2 = Curve_policy.resolve table cands in
          Alcotest.check (Alcotest.option Alcotest.string) "deterministic" r1 r2;
          (match r1 with
          | None -> ()
          | Some id ->
              if not (List.mem_assoc id table) then
                Alcotest.failf "resolved absent id %s" id);
          let expected =
            List.find_opt (fun c -> List.mem_assoc c table) cands
          in
          Alcotest.check
            (Alcotest.option Alcotest.string)
            "first-present" expected r1)
        tables)
    candidate_lists

let () =
  Alcotest.run "curve-policy"
    [
      ( "ris-11",
        [
          Alcotest.test_case "gold-book" `Quick test_gold_book;
          Alcotest.test_case "exact-resolution" `Quick test_exact_resolution;
          Alcotest.test_case "fallback-chain" `Quick test_fallback_chain;
          Alcotest.test_case "unmapped-gbp" `Quick test_unmapped_gbp;
          Alcotest.test_case "bare-key-order" `Quick test_bare_key_order;
          Alcotest.test_case "credit-benchmark" `Quick test_credit_benchmark;
          Alcotest.test_case "hypothetical-rates" `Quick test_hypothetical_rates;
          Alcotest.test_case "run-diagnostics" `Quick test_run_diagnostics;
          Alcotest.test_case "resolve-property" `Quick test_resolve_property;
        ] );
    ]

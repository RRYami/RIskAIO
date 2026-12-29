(** P1/P2 unit tests. Port coverage: money, calendar, currencies (core) and
    stats, options, config (engine). Golden values are hand-computed or
    published constants — no Python needed to run them. *)

open Risk_core
open Risk_engine

let eps = Alcotest.float 1e-12

(* --- money --- *)

let test_money_parse () =
  let m = Money.decimal_of_string "123.45" in
  Alcotest.check eps "value" 123.45 (Money.float_of m);
  Alcotest.check Alcotest.string "repr" "123.45" (Money.to_string m);
  let i = Money.decimal_of_int 7 in
  Alcotest.check eps "int" 7. (Money.float_of i)

let test_money_rejects () =
  let bad = [ ""; "abc"; "1.2.3"; "NaN"; "inf"; "1e"; "--5"; "." ] in
  List.iter
    (fun s ->
      match
        try Some (Money.decimal_of_string s)
        with Money.Invalid_decimal _ -> None
      with
      | None -> ()
      | Some _ -> Alcotest.fail ("accepted bad decimal: " ^ s))
    bad;
  (* overflow to inf is rejected *)
  match
    try Some (Money.decimal_of_string "1e999")
    with Money.Invalid_decimal _ -> None
  with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted 1e999"

let test_money_quantize () =
  let q s p =
    Money.to_string (Money.quantize_amount (Money.decimal_of_string s) p)
  in
  Alcotest.check Alcotest.string "half-up" "2.68" (q "2.675" 2);
  Alcotest.check Alcotest.string "half-up-neg" "-2.68" (q "-2.675" 2);
  Alcotest.check Alcotest.string "zero-places" "3" (q "2.5" 0);
  Alcotest.check Alcotest.string "neg-half" "-3" (q "-2.5" 0)

let test_money_exact () =
  (* 0.1 + 0.2 is not representable in binary float; the exact sum is 0.3. *)
  let a = Money.decimal_of_string "0.1" and b = Money.decimal_of_string "0.2" in
  Alcotest.check Alcotest.string "exact-sum" "3/10"
    (Q.to_string (Money.sum_exact [ a; b ]));
  Alcotest.check Alcotest.string "exact-value" "1/40"
    (Q.to_string (Money.exact_of (Money.decimal_of_string "0.025")))

(* --- taxonomy (P7b) --- *)

let test_taxonomy_roundtrip () =
  List.iter
    (fun s ->
      Alcotest.check Alcotest.string ("roundtrip:" ^ s) s
        (Refdata.string_of_inst_type (Refdata.inst_type_of_string s)))
    [
      "EQUITY";
      "ETF";
      "FUND";
      "FUTURE";
      "LISTED_OPTION";
      "GOV_BOND";
      "CORP_BOND";
      "CASH";
      "FX_FORWARD";
    ]

let test_taxonomy_rejects () =
  (match
     try Some (Refdata.inst_type_of_string "SWAP")
     with Invalid_argument _ -> None
   with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted unknown instrument type");
  (match
     try
       Some
         (Refdata.validate_terms Refdata.Listed_option
            [ ("strike", `Float 100.) ])
     with Invalid_argument _ -> None
   with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted option terms without expiry");
  (* Bonds require the full v2 set: country/issuer/ratings/par/issue_date. *)
  let gov_base =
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
  in
  Refdata.validate_terms Refdata.Gov_bond gov_base;
  (* notional is an accepted alias for par_value *)
  let no_par =
    List.filter (fun (k, _) -> k <> "par_value") gov_base
    @ [ ("notional", `Float 100.) ]
  in
  Refdata.validate_terms Refdata.Gov_bond no_par;
  List.iter
    (fun drop ->
      match
        try
          Some
            (Refdata.validate_terms Refdata.Gov_bond
               (List.filter (fun (k, _) -> k <> drop) gov_base))
        with Invalid_argument _ -> None
      with
      | None -> ()
      | Some _ -> Alcotest.fail ("accepted gov bond without " ^ drop))
    [ "country"; "issuer"; "issuer_rating"; "bond_rating"; "issue_date" ];
  match
    try
      Some
        (Refdata.validate_terms Refdata.Corp_bond
           (List.filter (fun (k, _) -> k <> "par_value") gov_base))
    with Invalid_argument _ -> None
  with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted bond without par_value/notional"

(* --- calendar --- *)

let d = Calendar.of_string

let test_easter () =
  Alcotest.check Alcotest.string "easter-2026" "2026-04-05"
    (Calendar.to_string (Calendar.easter_sunday 2026));
  Alcotest.check Alcotest.string "easter-2025" "2025-04-20"
    (Calendar.to_string (Calendar.easter_sunday 2025))

let test_target2 () =
  Alcotest.check Alcotest.bool "sat-not-biz" false
    (Calendar.is_business_day (d "2026-09-26"));
  Alcotest.check Alcotest.bool "tue-biz" true
    (Calendar.is_business_day (d "2026-09-22"));
  Alcotest.check Alcotest.bool "good-friday" false
    (Calendar.is_business_day (d "2026-04-03"));
  Alcotest.check Alcotest.bool "easter-mon" false
    (Calendar.is_business_day (d "2026-04-06"));
  Alcotest.check Alcotest.string "prev-biz" "2026-04-02"
    (Calendar.to_string (Calendar.previous_business_day (d "2026-04-07")))

let test_biz_arith () =
  Alcotest.check Alcotest.int "between-week" 5
    (Calendar.business_days_between (d "2026-09-21") (d "2026-09-28"));
  Alcotest.check Alcotest.int "between-none" 0
    (Calendar.business_days_between (d "2026-09-22") (d "2026-09-22"));
  Alcotest.check Alcotest.string "add-5" "2026-09-29"
    (Calendar.to_string (Calendar.add_business_days (d "2026-09-22") 5));
  let ending = Calendar.business_days_ending (d "2026-09-22") 3 in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "ending3"
    [ "2026-09-18"; "2026-09-21"; "2026-09-22" ]
    (List.map Calendar.to_string ending);
  Alcotest.check Alcotest.string "roundtrip" "2026-09-22"
    (Calendar.to_string (d "2026-09-22"))

(* --- currencies --- *)

let test_currencies () =
  Alcotest.check Alcotest.bool "eur" true
    (Currencies.is_iso_currency (Some "EUR"));
  Alcotest.check Alcotest.bool "jpy" true
    (Currencies.is_iso_currency (Some "JPY"));
  Alcotest.check Alcotest.bool "xau-excluded" false
    (Currencies.is_iso_currency (Some "XAU"));
  Alcotest.check Alcotest.bool "none" false (Currencies.is_iso_currency None);
  Alcotest.check Alcotest.bool "euro-word" false
    (Currencies.is_iso_currency (Some "EURO"))

(* --- stats --- *)

let test_ewma () =
  let w = Stats.ewma_weights 3 0.5 in
  (* ages 2,1,0 → raw 0.5*0.25, 0.5*0.5, 0.5 → normalised *)
  Alcotest.check eps "w0" (0.125 /. 0.875) w.(0);
  Alcotest.check eps "w2" (0.5 /. 0.875) w.(2);
  Alcotest.check eps "sums-to-1" 1. (w.(0) +. w.(1) +. w.(2))

let test_sample_cov () =
  let r = [| [| 1.; 2. |]; [| 3.; 4. |] |] in
  let c = Stats.sample_covariance r in
  Alcotest.check eps "c00" 2. c.(0).(0);
  Alcotest.check eps "c01" 2. c.(0).(1);
  Alcotest.check eps "c11" 2. c.(1).(1)

let test_psd () =
  (* full rank: no repair *)
  let c = Stats.psd_cholesky [| [| 2.; 1. |]; [| 1.; 2. |] |] in
  Alcotest.check Alcotest.bool "no-repair" false c.repaired;
  (* rank deficient: repaired, min eigenvalue ≈ 0 *)
  let c2 = Stats.psd_cholesky [| [| 1.; 1. |]; [| 1.; 1. |] |] in
  Alcotest.check Alcotest.bool "repaired" true c2.repaired;
  Alcotest.check (Alcotest.float 1e-9) "min-eig" 0. c2.min_eigenvalue;
  (* chol reproduces the repaired matrix: L L^T ≈ [[1,1],[1,1]] *)
  let l = c2.chol in
  Alcotest.check eps "recon00" 1.
    ((l.(0).(0) *. l.(0).(0)) +. (l.(0).(1) *. l.(0).(1)))

let test_var_es () =
  (* pnl [3;1;-2;-5], alpha 0.75: loss desc = 5,2,-1,-3; tail = {5} *)
  let t = Stats.var_es [| 3.; 1.; -2.; -5. |] ~alpha:0.75 ~weights:None in
  Alcotest.check eps "var" 5. t.var;
  Alcotest.check eps "es" 5. t.es;
  Alcotest.check Alcotest.int "boundary" 0 t.boundary;
  (* alpha 0.6 on [1;-1]: loss desc = 1,-1; tail_prob 0.4 → tail = {1} *)
  let t2 = Stats.var_es [| 1.; -1. |] ~alpha:0.6 ~weights:None in
  Alcotest.check eps "var2" 1. t2.var;
  Alcotest.check eps "es2" 1. t2.es

let test_components () =
  let pnl = [| 4.; 2.; -2.; -4. |] in
  let t = Stats.var_es pnl ~alpha:0.75 ~weights:None in
  (* tail = worst scenario only (index 3) *)
  let g = [| [| -4.; 1. |] |] in
  let ces = Stats.component_es g t in
  Alcotest.check eps "ces0" 4. ces.(0);
  Alcotest.check eps "ces1" (-1.) ces.(1);
  let band = Stats.var_band t (Array.length pnl) in
  Alcotest.check Alcotest.bool "band-nonempty" true (Array.length band >= 1)

let test_mc_shape () =
  let chol = (Stats.psd_cholesky [| [| 1.; 0.3 |]; [| 0.3; 1. |] |]).chol in
  let x =
    Stats.mc_shocks chol ~n:20000 ~seed:7 ~distribution:`Gaussian ~nu:5.
  in
  Alcotest.check Alcotest.int "rows" 20000 (Array.length x);
  Alcotest.check Alcotest.int "cols" 2 (Array.length x.(0));
  let m0 = Array.fold_left (fun a r -> a +. r.(0)) 0. x /. 20000. in
  Alcotest.check (Alcotest.float 0.05) "mean≈0" 0. m0;
  let v0 =
    Array.fold_left (fun a r -> a +. ((r.(0) -. m0) ** 2.)) 0. x /. 19999.
  in
  Alcotest.check (Alcotest.float 0.1) "var≈1" 1. v0;
  let xt =
    Stats.mc_shocks chol ~n:5000 ~seed:7 ~distribution:`Student_t ~nu:5.
  in
  Alcotest.check Alcotest.int "t-rows" 5000 (Array.length xt)

(* --- options --- *)

let test_ndtr () =
  Alcotest.check eps "ndtr0" 0.5 (Options.ndtr 0.);
  Alcotest.check eps "ndtr1" 0.8413447460685429 (Options.ndtr 1.);
  Alcotest.check eps "ndtr-1.96" 0.024997895148220435 (Options.ndtr (-1.96));
  Alcotest.check eps "ndtr5" 0.9999997133484281 (Options.ndtr 5.)

let test_put_call_parity () =
  let s = [| 100.; 90.; 110. |]
  and r = [| 0.03; 0.03; 0.05 |]
  and b = [| 0.01; 0.01; 0.02 |] in
  let c = Options.black_scholes ~s ~k:100. ~t:1. ~r ~b ~sigma:0.2 ~call:true in
  let p = Options.black_scholes ~s ~k:100. ~t:1. ~r ~b ~sigma:0.2 ~call:false in
  Array.iteri
    (fun i _ ->
      let fwd =
        (s.(i) *. exp ((b.(i) -. r.(i)) *. 1.)) -. (100. *. exp (-.r.(i) *. 1.))
      in
      Alcotest.check eps ("parity" ^ string_of_int i) fwd (c.(i) -. p.(i)))
    s

let test_american_bounds () =
  let s = [| 100. |] and r = [| 0.05 |] and b = [| 0.02 |] in
  let euro =
    Options.black_scholes ~s ~k:100. ~t:1. ~r ~b ~sigma:0.25 ~call:true
  in
  let amer = Options.baw ~s ~k:100. ~t:1. ~r ~b ~sigma:0.25 ~call:true in
  Alcotest.check Alcotest.bool "amer>=euro" true (amer.(0) >= euro.(0) -. 1e-12);
  Alcotest.check Alcotest.bool "amer>=intrinsic" true
    (amer.(0) >= s.(0) -. 100. -. 1e-9);
  (* no early exercise when b >= r for a call → equals european *)
  let b2 = [| 0.06 |] in
  let amer2 = Options.baw ~s ~k:100. ~t:1. ~r ~b:b2 ~sigma:0.25 ~call:true in
  let euro2 =
    Options.black_scholes ~s ~k:100. ~t:1. ~r ~b:b2 ~sigma:0.25 ~call:true
  in
  Alcotest.check eps "no-early=b" euro2.(0) amer2.(0);
  (* expiry intrinsic *)
  let expd =
    Options.option_price ~style:"AMERICAN" ~s ~k:100. ~t:0. ~r ~q:0.03
      ~sigma:0.25 ~call:false
  in
  Alcotest.check eps "expired-put" 0. expd.(0);
  (* Extreme rate shocks can drive the approximate exercise boundary below
     the strike. Immediate exercise must still respect intrinsic and European
     lower bounds rather than returning S - K when that difference is negative. *)
  let s = 84.37919951646262
  and k = 139.08000000000001
  and t = 0.71031746031746035
  and r = -0.67046460865112079
  and q = 0.0030109999999999998
  and sigma = 0.222687 in
  let b = r -. q in
  let euro = Options.bs_1 ~s ~k ~t ~r ~b ~sigma ~call:true in
  let amer = Options.bs2002_1 ~s ~k ~t ~r ~b ~sigma ~call:true in
  Alcotest.check eps "negative-rate-euro-floor" euro amer

(* --- config --- *)

let test_config_defaults () =
  let c = Config.default in
  Config.validate c;
  Alcotest.check Alcotest.string "kind" "risk" (Config.kind c);
  Alcotest.check_raises "history-days"
    (Invalid_argument "history_days must be >= 250 (Q12)") (fun () ->
      Config.validate { c with history_days = 200 });
  Alcotest.check_raises "curve-pcs"
    (Invalid_argument "curve_pcs must be in 0..12") (fun () ->
      Config.validate { c with curve_pcs = 13 })

let test_config_roundtrip () =
  let c = Config.default in
  let j = Config.to_yojson c in
  let back = Config.of_yojson j in
  let rej = Config.to_yojson back in
  Alcotest.check Alcotest.string "json-stable" (Yojson.Basic.to_string j)
    (Yojson.Basic.to_string rej);
  (* backtest configs keep the key (risk configs omit it, like Python) *)
  let b = { c with backtest = Some { days = 250; confidence = 0.99 } } in
  Alcotest.check Alcotest.string "backtest-kind" "backtest" (Config.kind b);
  let bj = Config.to_yojson b |> Yojson.Basic.to_string in
  Alcotest.check Alcotest.string "backtest-roundtrip" bj
    (Config.of_yojson (Config.to_yojson b)
    |> Config.to_yojson |> Yojson.Basic.to_string)

let test_config_vol_compat () =
  (* pre-vol fixture configs (no vol_* keys) default to frozen *)
  let minimal =
    Config.of_yojson
      (`Assoc
         [
           ("method", `String "historical");
           ("confidences", `List [ `Float 0.99 ]);
           ("horizons", `List [ `Int 1 ]);
           ("history_days", `Int 500);
           ("weighting", `String "equal");
           ("brw_lambda", `Float 0.99);
           ("covariance", `String "ewma");
           ("ewma_lambda", `Float 0.97);
           ("curve_pcs", `Int 3);
           ("distribution", `String "gaussian");
           ("nu", `Float 5.0);
           ("n_scenarios", `Int 10000);
           ("seed", `Int 0);
           ("component_confidence", `Float 0.99);
           ("ucits_limit", `Float 0.2);
           ("stress", `List []);
           ("historical_windows", `List []);
           ("worst_window_days", `Int 20);
           ("chunk_size", `Int 2000);
           ("backtest", `Null);
           ("vol_model", `Null);
           ("vol_pcs", `Null);
           ("vol_universe", `Null);
         ])
  in
  Alcotest.check Alcotest.bool "frozen-default" true
    (minimal.vol_model = Config.Frozen
    && minimal.vol_pcs = 0 && minimal.vol_universe = []);
  Config.validate minimal;
  (match
     try Some (Config.validate { minimal with vol_model = Config.Bootstrap })
     with Invalid_argument _ -> None
   with
  | None -> ()
  | Some _ -> Alcotest.fail "bootstrap without universe accepted");
  match
    try
      Some
        (Config.validate
           {
             minimal with
             vol_model = Config.Gaussian;
             vol_universe = [ "EQ1" ];
           })
    with Invalid_argument _ -> None
  with
  | None -> ()
  | Some _ -> Alcotest.fail "gaussian without montecarlo accepted"

(* --- fixtures (gated on RISK_AI_FIXTURES) --- *)

let test_fixtures () =
  match Sys.getenv_opt "RISK_AI_FIXTURES" with
  | None -> Alcotest.skip ()
  | Some dir ->
      let holdings =
        Holdings.holdings_of_file (Filename.concat dir "holdings.json")
      in
      let bundle =
        Marketdata.bundle_of_file (Filename.concat dir "marketdata.json")
      in
      let config =
        Config.of_yojson
          (Yojson.Basic.from_file (Filename.concat dir "config.json"))
      in
      Config.validate config;
      Alcotest.check Alcotest.bool "holdings-nonempty" true (holdings <> []);
      Alcotest.check Alcotest.bool "prices-nonempty" true (bundle.prices <> []);
      Alcotest.check Alcotest.bool "fx-nonempty" true (bundle.fx <> []);
      Alcotest.check Alcotest.bool "curves-nonempty" true (bundle.curves <> [])

(* --- db read contract (P7.3, no Postgres needed) --- *)

let db_curve_tuples () =
  List.concat_map
    (fun date ->
      List.mapi
        (fun i (tenor, ty) ->
          {
            Risk_db.Db.date;
            curve_id = "SWAP:USD";
            tenor;
            tenor_years = ty;
            zero_rate = 0.03 +. (float_of_int i *. 0.001);
          })
        Marketdata.tenors)
    [ "2024-08-21"; "2024-08-22" ]

let db_test_bundle () =
  Risk_db.Db.bundle_of_tuples
    ~prices:
      [
        {
          Risk_db.Db.instrument_id = "EQ1";
          date = "2024-08-21";
          close = "100.00";
          currency = "USD";
        };
        {
          Risk_db.Db.instrument_id = "EQ1";
          date = "2024-08-22";
          close = "101.00";
          currency = "USD";
        };
      ]
    ~fx:
      [
        {
          Risk_db.Db.date = "2024-08-21";
          currency = "USD";
          rate_to_eur = "0.9";
        };
        {
          Risk_db.Db.date = "2024-08-22";
          currency = "USD";
          rate_to_eur = "0.9";
        };
      ]
    ~curves:(db_curve_tuples ())
    ~vols:[ { Risk_db.Db.instrument_id = "EQ1"; atm_vol_30d = 0.2 } ]
    ~spreads:[ { Risk_db.Db.instrument_id = "EQ1"; spread = 0.01 } ]
    ~dividends:[ { Risk_db.Db.instrument_id = "EQ1"; dividend_yield = 0.015 } ]

let test_db_contract_ok () =
  let bundle = db_test_bundle () in
  let as_of = Calendar.of_string "2024-08-22" in
  let state = Market.market_state bundle as_of in
  let usd = List.assoc "SWAP:USD" state.Market.curves in
  Alcotest.check Alcotest.bool "usd-sloped" true
    (usd.(0) < usd.(Array.length usd - 1));
  Alcotest.check eps "dividend" 0.015 (List.assoc "EQ1" state.Market.dividends);
  Alcotest.check eps "close-exact" 101.0
    (Money.float_of
       (List.find
          (fun (r : Marketdata.price_row) -> Calendar.equal r.date as_of)
          bundle.Marketdata.prices)
         .close)

let test_db_contract_grid_reject () =
  let curves = List.tl (db_curve_tuples ()) in
  match
    try
      Some
        (Risk_db.Db.bundle_of_tuples ~prices:[] ~fx:[] ~curves ~vols:[]
           ~spreads:[] ~dividends:[])
    with Invalid_argument _ -> None
  with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted gappy curve grid"

(* --- bond curves (issuer/rating/gov) --- *)

let bond_test_grid curve_id base =
  List.map
    (fun (tenor, yrs) ->
      {
        Marketdata.date = Calendar.of_string "2024-08-22";
        curve_id;
        tenor;
        tenor_years = yrs;
        zero_rate = base +. (0.0005 *. yrs);
      })
    Marketdata.tenors

let bond_test_state ?(with_issuer = true) () =
  let as_of = Calendar.of_string "2024-08-22" in
  let curves =
    bond_test_grid "SWAP:EUR" 0.02
    @ bond_test_grid "SWAP:USD" 0.035
    @ bond_test_grid "GOV:DE:EUR" 0.0202
    @ bond_test_grid "RATING:BBB:USD" 0.047
    @
    if with_issuer then bond_test_grid "ISSUER:US energy co 0:USD" 0.05 else []
  in
  let bundle : Marketdata.bundle =
    {
      prices =
        [
          {
            Marketdata.instrument_id = "DUMMY";
            date = as_of;
            close = Money.decimal_of_string "100.00";
            currency = "EUR";
          };
        ];
      fx =
        [
          {
            date = as_of;
            currency = "EUR";
            rate_to_eur = Money.decimal_of_string "1.0";
          };
          {
            date = as_of;
            currency = "USD";
            rate_to_eur = Money.decimal_of_string "0.9";
          };
        ];
      curves;
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  Market.market_state bundle as_of

let bond_inst iid ty ccy terms : Refdata.instrument_record =
  {
    instrument_id = iid;
    inst_type = ty;
    currency = ccy;
    terms;
    overlay = false;
    base_instrument_id = None;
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

let holding iid qty : Holdings.holding_row =
  {
    Holdings.instrument_id = iid;
    quantity = Money.decimal_of_string qty;
    market_value_local = Money.decimal_of_string "0";
    currency = "";
    price = None;
    raw_identifier = "";
    raw_identifier_type = "";
  }

let test_bond_gov_curve () =
  let state = bond_test_state () in
  let inst = bond_inst "GOV1" Refdata.Gov_bond "EUR" (gov_terms ()) in
  let book =
    Pricing.build_book
      [ holding "GOV1" "10" ]
      [ ("GOV1", inst) ]
      state "EUR" None
  in
  match book.Pricing.bonds with
  | [ b ] ->
      Alcotest.check Alcotest.string "gov-curve" "GOV:DE:EUR" b.Pricing.curve;
      Alcotest.check (Alcotest.float 1e-12) "gov-face" 1000. b.Pricing.face
  | _ -> Alcotest.fail "expected one gov bond"

let test_bond_issuer_preferred () =
  let state = bond_test_state () in
  let inst = bond_inst "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let book =
    Pricing.build_book [ holding "C1" "5" ] [ ("C1", inst) ] state "EUR" None
  in
  match book.Pricing.bonds with
  | [ b ] ->
      Alcotest.check Alcotest.string "issuer-curve" "ISSUER:US energy co 0:USD"
        b.Pricing.curve;
      Alcotest.check (Alcotest.float 1e-12) "corp-face" 500. b.Pricing.face
  | _ -> Alcotest.fail "expected one corp bond"

let test_bond_rating_fallback () =
  let state = bond_test_state ~with_issuer:false () in
  let inst = bond_inst "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let book =
    Pricing.build_book [ holding "C1" "5" ] [ ("C1", inst) ] state "EUR" None
  in
  match book.Pricing.bonds with
  | [ b ] ->
      Alcotest.check Alcotest.string "rating-curve" "RATING:BBB:USD"
        b.Pricing.curve
  | _ -> Alcotest.fail "expected one corp bond"

let test_bond_no_curve_fails () =
  let as_of = Calendar.of_string "2024-08-22" in
  let bundle : Marketdata.bundle =
    {
      prices =
        [
          {
            Marketdata.instrument_id = "DUMMY";
            date = as_of;
            close = Money.decimal_of_string "100.00";
            currency = "EUR";
          };
        ];
      fx =
        [
          {
            date = as_of;
            currency = "EUR";
            rate_to_eur = Money.decimal_of_string "1.0";
          };
          {
            date = as_of;
            currency = "USD";
            rate_to_eur = Money.decimal_of_string "0.9";
          };
        ];
      curves = bond_test_grid "SWAP:USD" 0.035;
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  let state = Market.market_state bundle as_of in
  let inst = bond_inst "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  match
    try
      Some
        (Pricing.build_book
           [ holding "C1" "5" ]
           [ ("C1", inst) ]
           state "EUR" None)
    with Pricing.Book_error _ -> None
  with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted corp bond with no issuer/rating curve"

let test_bond_gov_uses_gov_not_swap () =
  (* Same 5y zero-coupon economics on GOV vs SWAP must differ when the
     curves differ — i.e. pricing reads the gov curve, not the ccy curve. *)
  let state = bond_test_state () in
  let gov_grid = List.assoc "GOV:DE:EUR" state.Market.curves in
  let swap_grid = List.assoc "SWAP:EUR" state.Market.curves in
  let w = (Market.interp_weights [| 5. |]).(0) in
  let z_of grid =
    let acc = ref 0. in
    Array.iteri (fun i x -> acc := !acc +. (x *. w.(i))) grid;
    !acc
  in
  let zg, zs = (z_of gov_grid, z_of swap_grid) in
  Alcotest.check Alcotest.bool "curves-differ" true (abs_float (zg -. zs) > 1e-9);
  let inst = bond_inst "GOV1" Refdata.Gov_bond "EUR" (gov_terms ()) in
  let book =
    Pricing.build_book
      [ holding "GOV1" "1" ]
      [ ("GOV1", inst) ]
      state "EUR" None
  in
  let b = List.hd book.Pricing.bonds in
  Alcotest.check Alcotest.string "uses-gov" "GOV:DE:EUR" b.Pricing.curve

let test_bond_ytm_par () =
  (* 5y annual 5% par bond: price=1 ⇒ YTM=5%, Mac<5, Mod=Mac/1.05, conv>0. *)
  let times = [| 1.; 2.; 3.; 4.; 5. |] in
  let cfs = [| 0.05; 0.05; 0.05; 0.05; 1.05 |] in
  let y = Pricing.bond_ytm times cfs 1 1. in
  Alcotest.check (Alcotest.float 1e-9) "ytm-par" 0.05 y;
  let mac, modv, conv = Pricing.bond_mac_mod_conv times cfs 1 y in
  Alcotest.check Alcotest.bool "mac-range" true (mac > 4. && mac < 5.);
  Alcotest.check (Alcotest.float 1e-9) "mod" (mac /. 1.05) modv;
  Alcotest.check Alcotest.bool "conv-pos" true (conv > 0.);
  (* roundtrip: price at solved y must be par *)
  Alcotest.check (Alcotest.float 1e-9) "price-roundtrip" 1.
    (Pricing.bond_price_at_y times cfs 1 y)

let test_bond_ytm_zero () =
  (* 5y zero: P=1/(1+y)^5 ⇒ y=P^(-1/5)-1; Mac=5, Mod=5/(1+y). *)
  let times = [| 5. |] and cfs = [| 1. |] in
  let target = 1. /. (1.04 ** 5.) in
  let y = Pricing.bond_ytm times cfs 1 target in
  Alcotest.check (Alcotest.float 1e-9) "ytm-zero" 0.04 y;
  let mac, modv, conv = Pricing.bond_mac_mod_conv times cfs 1 y in
  Alcotest.check (Alcotest.float 1e-9) "mac-zero" 5. mac;
  Alcotest.check (Alcotest.float 1e-9) "mod-zero" (5. /. 1.04) modv;
  Alcotest.check Alcotest.bool "conv-zero-pos" true (conv > 0.)

let test_bond_ytm_fixtures () =
  (* Engine YTM must match independent periodic solve on local PV. *)
  let state = bond_test_state () in
  let gov = bond_inst "GOV1" Refdata.Gov_bond "EUR" (gov_terms ()) in
  let corp = bond_inst "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let book =
    Pricing.build_book
      [ holding "GOV1" "10"; holding "C1" "5" ]
      [ ("GOV1", gov); ("C1", corp) ]
      state "EUR" None
  in
  let curve_ids = Pricing.curve_ids book in
  let ir_names =
    List.concat_map
      (fun cid ->
        List.map (fun (tenor, _) -> "IR:" ^ cid ^ ":" ^ tenor) Marketdata.tenors)
      curve_ids
  in
  let names = Array.of_list ([ "FX:USD" ] @ ir_names) in
  let factors : Market.factor_set =
    {
      names;
      index = List.mapi (fun i n -> (n, i)) (Array.to_list names);
      history = [||];
      return_dates = [||];
    }
  in
  let pricer =
    {
      Pricing.book;
      state;
      factors;
      n_pos = 2;
      lin_pos = [||];
      lin_f = [||];
      lin_v0 = [||];
      pos_ccy = [| "EUR"; "USD" |];
      fut_f0 = [||];
      fx_ccys = [ "EUR"; "USD" ];
      rolled = Hashtbl.create 0;
    }
  in
  let e = Pricing.exposures pricer in
  List.iter
    (fun (b : Pricing.bond_spec) ->
      let y = e.Pricing.ytm.(b.pos) in
      Alcotest.check Alcotest.bool "ytm-finite" true (Float.is_finite y);
      Alcotest.check Alcotest.bool "mac-range" true
        (e.Pricing.mac.(b.pos) > 0. && e.Pricing.mac.(b.pos) < 30.);
      Alcotest.check Alcotest.bool "mod-lt-mac" true
        (e.Pricing.mod_ytm.(b.pos) <= e.Pricing.mac.(b.pos));
      Alcotest.check Alcotest.bool "conv-pos" true
        (e.Pricing.convexity.(b.pos) > 0.);
      Alcotest.check Alcotest.bool "conv-eff-pos" true
        (e.Pricing.convexity_eff.(b.pos) > 0.);
      (* YTM price must reproduce the engine local PV *)
      let fx_ccy = List.assoc b.currency state.Market.fx in
      let base_fx = List.assoc "EUR" state.Market.fx in
      let target =
        e.Pricing.market_value.(b.pos) *. base_fx /. (b.face *. fx_ccy)
      in
      Alcotest.check (Alcotest.float 1e-9) "ytm-roundtrip" target
        (Pricing.bond_price_at_y b.times b.cashflows b.freq y))
    book.Pricing.bonds

(* --- pricing scratch reuse (P7d regression) --- *)

(** Minimal pricer with [npos] positions (cash only; never priced). *)
let ws_test_pricer npos =
  let date = Calendar.of_string "2024-08-21" in
  let positions =
    List.init npos (fun i ->
        {
          Pricing.index = i;
          instrument_id = Printf.sprintf "P%d" i;
          inst_type = Refdata.Cash;
          currency = "EUR";
          quantity = 1.;
          issuer = "";
          sector = "";
          country = "";
          portfolio = "";
        })
  in
  let book : Pricing.book =
    {
      Pricing.positions;
      base_currency = "EUR";
      linear = [];
      futures = [];
      options = [];
      bonds = [];
      cash = List.init npos Fun.id;
      fx_forwards = [];
    }
  in
  let state : Market.market_state =
    {
      Market.as_of = date;
      prices = [];
      price_ccy = [];
      fx = [];
      curves = [];
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  let factors : Market.factor_set =
    { Market.names = [||]; index = []; history = [||]; return_dates = [||] }
  in
  {
    Pricing.book;
    state;
    factors;
    n_pos = npos;
    lin_pos = [||];
    lin_f = [||];
    lin_v0 = [||];
    pos_ccy = Array.make npos "EUR";
    fut_f0 = [||];
    fx_ccys = [];
    rolled = Hashtbl.create 0;
  }

let test_ws_reuse () =
  (* Buffers must be exact-sized: a wider leftover from another book used to
     be reused, corrupting folds over physical rows (found via the API
     roundtrip + vol-e2e suite order). *)
  let a = Pricing.ws_out (ws_test_pricer 16) 10 in
  Alcotest.check Alcotest.int "rows" 10 (Array.length a);
  Alcotest.check Alcotest.int "cols" 16 (Array.length a.(0));
  a.(0).(0) <- 7.;
  let b = Pricing.ws_out (ws_test_pricer 2) 10 in
  Alcotest.check Alcotest.int "narrow-cols" 2 (Array.length b.(0));
  Alcotest.check (Alcotest.float 0.) "zeroed" 0. b.(0).(0);
  let c = Pricing.ws_out (ws_test_pricer 2) 5 in
  Alcotest.check Alcotest.int "short-rows" 5 (Array.length c)

(* --- api (P7d) --- *)

let api_svc () =
  Risk_api.Service.make (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))

let test_api_roundtrip () =
  match Sys.getenv_opt "RISK_AI_FIXTURES" with
  | None -> Alcotest.skip ()
  | Some dir ->
      let instruments =
        Refdata.instruments_of_file (Filename.concat dir "instruments.json")
      in
      let holdings =
        Holdings.holdings_of_file (Filename.concat dir "holdings.json")
      in
      let bundle =
        Marketdata.bundle_of_file (Filename.concat dir "marketdata.json")
      in
      let config =
        Config.of_yojson
          (Yojson.Basic.from_file (Filename.concat dir "config.json"))
      in
      let manifest =
        Yojson.Basic.from_file (Filename.concat dir "manifest.json")
      in
      let open Yojson.Basic.Util in
      let as_of =
        manifest |> member "as_of" |> to_string |> Calendar.of_string
      in
      let inputs : Run.engine_inputs =
        {
          holdings;
          instruments;
          bundle;
          as_of;
          base_currency = "EUR";
          row_portfolios = None;
          surf_fits = [];
        }
      in
      let svc = api_svc () in
      let job =
        Lwt_main.run
          (let open Lwt.Infix in
           Risk_api.Service.submit svc ~inputs ~config >>= fun j ->
           Risk_api.Service.await svc j.Risk_api.Job.id)
      in
      Alcotest.check Alcotest.string "status" "done"
        (Risk_api.Job.string_of_status job.Risk_api.Job.status);
      Alcotest.check Alcotest.bool "rows" true (job.Risk_api.Job.rows <> []);
      Alcotest.check Alcotest.bool "diag" true
        (List.mem_assoc "method" job.Risk_api.Job.diagnostics)

let test_api_cancel () =
  let entered = Atomic.make false and release = Atomic.make false in
  let runner _ _ ~should_cancel =
    Atomic.set entered true;
    let n = ref 0 in
    while (not (Atomic.get release)) && !n < 2000 do
      Thread.delay 0.005;
      incr n
    done;
    match should_cancel with
    | Some f when f () -> raise (Run.Engine_cancelled "test-cancel")
    | _ -> failwith "cancel flag was not observed"
  in
  let as_of = Calendar.of_string "2024-08-22" in
  let inputs : Run.engine_inputs =
    {
      holdings = [];
      instruments = [];
      bundle = Risk_api.Job.(placeholder_inputs as_of "EUR").bundle;
      as_of;
      base_currency = "EUR";
      row_portfolios = None;
      surf_fits = [];
    }
  in
  let svc = api_svc () in
  let job =
    Lwt_main.run
      (Risk_api.Service.submit ~runner svc ~inputs ~config:Config.default)
  in
  let n = ref 0 in
  while (not (Atomic.get entered)) && !n < 2000 do
    Thread.delay 0.005;
    incr n
  done;
  Alcotest.check Alcotest.bool "runner-started" true (Atomic.get entered);
  Lwt_main.run (Risk_api.Service.cancel svc job.Risk_api.Job.id) |> ignore;
  Atomic.set release true;
  let done_ =
    Lwt_main.run (Risk_api.Service.await ~timeout_s:30. svc job.Risk_api.Job.id)
  in
  Alcotest.check Alcotest.string "cancelled" "cancelled"
    (Risk_api.Job.string_of_status done_.Risk_api.Job.status)

let test_api_routes () =
  let svc = api_svc () in
  let call meth path =
    let req = Cohttp.Request.make ~meth (Uri.of_string ("http://x" ^ path)) in
    Lwt_main.run (Risk_api.Server.callback svc () req Cohttp_lwt.Body.empty)
  in
  let code_of (resp, _) =
    Cohttp.Code.code_of_status (Cohttp.Response.status resp)
  in
  Alcotest.check Alcotest.int "health" 200 (code_of (call `GET "/health"));
  Alcotest.check Alcotest.int "unknown" 404 (code_of (call `GET "/nope"));
  Alcotest.check Alcotest.int "missing-run" 404
    (code_of (call `GET "/api/runs/nope"));
  (match Lwt_main.run (Risk_api.Service.get svc "nope") with
  | None -> ()
  | Some _ -> Alcotest.fail "found nonexistent run");
  match
    try
      ignore (Lwt_main.run (Risk_api.Service.cancel svc "nope"));
      None
    with Not_found -> Some ()
  with
  | Some () -> ()
  | None -> Alcotest.fail "cancel of nonexistent run did not raise"

(* --- csv --- *)

let test_csv_basic () =
  let rows = Csv.parse_string "a,b,c\n1,2,3\n4,5,6\n" in
  Alcotest.check Alcotest.int "nrows" 3 (List.length rows);
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "hdr" [ "a"; "b"; "c" ] (List.nth rows 0);
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "row2" [ "4"; "5"; "6" ] (List.nth rows 2)

let test_csv_quoted () =
  let rows =
    Csv.parse_string "a,b\n\"x,y\",\"p\"\"q\"\nplain,\"multi\nline\"\n"
  in
  Alcotest.check Alcotest.int "nrows" 3 (List.length rows);
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "comma+escape" [ "x,y"; "p\"q" ] (List.nth rows 1);
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "newline" [ "plain"; "multi\nline" ] (List.nth rows 2)

let test_csv_crlf_no_trailing () =
  let rows = Csv.parse_string "a,b\r\n1,2" in
  Alcotest.check Alcotest.int "nrows" 2 (List.length rows);
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "row" [ "1"; "2" ] (List.nth rows 1)

let test_csv_rejects () =
  (match
     try Some (Csv.parse_string "a,b\n\"oops,1,2\n")
     with Csv.Csv_error _ -> None
   with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted unterminated quote");
  (match
     try Some (Csv.check_width [ [ "a"; "b" ]; [ "1" ] ])
     with Csv.Csv_error _ -> None
   with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted ragged row");
  match
    try Some (Csv.header_index [ [ "a"; "a" ] ]) with Csv.Csv_error _ -> None
  with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted duplicate column"

let test_csv_col () =
  let rows = Csv.check_width (Csv.parse_string "a,b\n1, 2 \n") in
  let idx = Csv.header_index rows in
  Alcotest.check Alcotest.string "trimmed" "2"
    (Csv.col idx "b" (List.nth rows 1))

(* --- quotes --- *)

let test_quotes_roundtrip () =
  let s, k, r, q, sg = (100., 110., 0.02, 0.01, 0.3) in
  let tq = Risk_engine.Quotes.t_years ~date:"2024-08-21" ~expiry:"2025-02-20" in
  let px =
    (Risk_engine.Options.black_scholes ~s:[| s |] ~k ~t:tq ~r:[| r |]
       ~b:[| r -. q |]
       ~sigma:sg ~call:true).(0)
  in
  let qot : Risk_engine.Quotes.quote =
    {
      date = "2024-08-21";
      underlying = "SOXX";
      expiry = "2025-02-20";
      right = Risk_engine.Quotes.Call;
      strike = k;
      bid = px -. 0.05;
      ask = px +. 0.05;
      mid = px;
      spot = s;
      rate = r;
      div = q;
    }
  in
  Alcotest.check Alcotest.bool "otm" true (Risk_engine.Quotes.is_otm qot ~t:tq);
  Alcotest.check (Alcotest.float 1e-9) "iv" sg
    (Risk_engine.Quotes.iv_of_quote qot ~t:tq);
  (* ITM put with K > F is not OTM *)
  let itm = { qot with right = Risk_engine.Quotes.Put } in
  Alcotest.check Alcotest.bool "itm-excluded" false
    (Risk_engine.Quotes.is_otm itm ~t:tq);
  (* crossed market raises *)
  let crossed = { qot with bid = px +. 1.; ask = px -. 1. } in
  match
    try Some (Risk_engine.Quotes.iv_of_quote crossed ~t:tq)
    with Risk_engine.Quotes.Quotes_error _ -> None
  with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted crossed market"

let test_quotes_amer () =
  (* BS-2002 roundtrip: price American at known sigma, invert, recover.
     Includes ITM contracts where the European inverter cannot go. *)
  let s, r, q = (100., 0.05, 0.01) in
  let cases =
    [
      (true, 90.0, 0.5, 0.30);
      (* ITM call *)
      (true, 110.0, 0.5, 0.30);
      (* OTM call *)
      (false, 110.0, 0.25, 0.40);
      (* ITM put, short-dated, high rate: large early premium *)
      (false, 90.0, 0.25, 0.40);
      (* OTM put *)
      (false, 100.0, 1.0, 0.25);
      (* ATM put *)
    ]
  in
  List.iter
    (fun (call, k, t, sg) ->
      let px =
        Risk_engine.Options.bs2002_1 ~s ~k ~t ~r ~b:(r -. q) ~sigma:sg ~call
      in
      let right =
        if call then Risk_engine.Quotes.Call else Risk_engine.Quotes.Put
      in
      let qot : Risk_engine.Quotes.quote =
        {
          date = "2024-08-21";
          underlying = "SOXX";
          expiry = "2025-02-20";
          right;
          strike = k;
          bid = px -. 0.02;
          ask = px +. 0.02;
          mid = px;
          spot = s;
          rate = r;
          div = q;
        }
      in
      let got = Risk_engine.Quotes.iv_of_quote_amer qot ~t in
      Alcotest.check (Alcotest.float 1e-9)
        (Printf.sprintf "amer-recover %s K=%.0f" (if call then "C" else "P") k)
        sg got)
    cases;
  (* bias demo: an American ITM put price inverted with Black overstates IV *)
  let tq = Risk_engine.Quotes.t_years ~date:"2024-08-21" ~expiry:"2024-11-20" in
  let k, sg = (110.0, 0.40) in
  let px =
    (Risk_engine.Options.baw ~s:[| s |] ~k ~t:tq ~r:[| r |]
       ~b:[| r -. q |]
       ~sigma:sg ~call:false).(0)
  in
  let euro =
    (Risk_engine.Options.black_scholes ~s:[| s |] ~k ~t:tq ~r:[| r |]
       ~b:[| r -. q |]
       ~sigma:sg ~call:false).(0)
  in
  Alcotest.check Alcotest.bool "amer-premium-positive" true (px > euro +. 0.01);
  let qot : Risk_engine.Quotes.quote =
    {
      date = "2024-08-21";
      underlying = "SOXX";
      expiry = "2024-11-20";
      right = Risk_engine.Quotes.Put;
      strike = k;
      bid = px -. 0.02;
      ask = px +. 0.02;
      mid = px;
      spot = s;
      rate = r;
      div = q;
    }
  in
  let amer = Risk_engine.Quotes.iv_of_quote_amer qot ~t:tq in
  Alcotest.check (Alcotest.float 0.02) "amer-unbiased" sg amer

let test_quotes_grid_itm () =
  (* ITM quotes are kept and inverted through BS-2002 (needed for books
     holding ITM Americans); OTM through Black. *)
  let s, r, q, sg = (100., 0.05, 0.01, 0.35) in
  let t = Risk_engine.Quotes.t_years ~date:"2024-08-21" ~expiry:"2025-02-20" in
  let mk right strike =
    let call = right = Risk_engine.Quotes.Call in
    let px =
      Risk_engine.Options.bs2002_1 ~s ~k:strike ~t ~r ~b:(r -. q) ~sigma:sg
        ~call
    in
    {
      Risk_engine.Quotes.date = "2024-08-21";
      underlying = "SOXX";
      expiry = "2025-02-20";
      right;
      strike;
      bid = px -. 0.02;
      ask = px +. 0.02;
      mid = px;
      spot = s;
      rate = r;
      div = q;
    }
  in
  let gs =
    Risk_engine.Quotes.to_grids
      [ mk Risk_engine.Quotes.Put 110.; mk Risk_engine.Quotes.Call 110. ]
  in
  Alcotest.check Alcotest.int "one-expiry" 1 (List.length gs);
  let g = List.hd gs in
  Alcotest.check Alcotest.int "two-strikes" 2
    (Array.length g.Risk_engine.Quotes.k);
  Array.iter
    (fun v -> Alcotest.check (Alcotest.float 1e-6) "iv" sg v)
    g.Risk_engine.Quotes.iv;
  (* stale mid below intrinsic is rejected, not fitted *)
  let bad = mk Risk_engine.Quotes.Put 110. in
  let bad = { bad with Risk_engine.Quotes.mid = 0.5 } in
  match
    try Some (Risk_engine.Quotes.to_grids [ bad ])
    with Risk_engine.Quotes.Quotes_error _ -> None
  with
  | None -> ()
  | Some _ -> Alcotest.fail "accepted stale mid"

let test_quotes_grid () =
  let mk k mid =
    {
      Risk_engine.Quotes.date = "2024-08-21";
      underlying = "SOXX";
      expiry = "2025-02-20";
      right = Risk_engine.Quotes.Call;
      strike = k;
      bid = mid -. 0.02;
      ask = mid +. 0.02;
      mid;
      spot = 100.;
      rate = 0.02;
      div = 0.01;
    }
  in
  (* OTM call mids from Black at two vols; insert out of order.
     Mids are generated at the same t the inversion uses. *)
  let t = Risk_engine.Quotes.t_years ~date:"2024-08-21" ~expiry:"2025-02-20" in
  let px sg k =
    (Risk_engine.Options.black_scholes ~s:[| 100. |] ~k ~t ~r:[| 0.02 |]
       ~b:[| 0.01 |] ~sigma:sg ~call:true).(0)
  in
  let gs =
    Risk_engine.Quotes.to_grids
      [ mk 120. (px 0.3 120.); mk 105. (px 0.25 105.) ]
  in
  Alcotest.check Alcotest.int "one-expiry" 1 (List.length gs);
  let g = List.hd gs in
  Alcotest.check (Alcotest.float 1e-9) "t" t g.Risk_engine.Quotes.t;
  Alcotest.check Alcotest.bool "sorted" true
    (g.Risk_engine.Quotes.k.(0) < g.Risk_engine.Quotes.k.(1));
  Alcotest.check (Alcotest.float 1e-6) "iv-lo" 0.25 g.Risk_engine.Quotes.iv.(0);
  Alcotest.check (Alcotest.float 1e-6) "iv-hi" 0.3 g.Risk_engine.Quotes.iv.(1)

(* Reference: fixtures/ssvi-cal-v1/scipy_reference.json ("from_atm" run),
   generated outside the repo (seed 7, 20bp noise). Found via
   RISK_AI_FIXTURES or a cwd-relative search; missing file = skip, matching
   the other fixture-gated tests (fixtures/ is gitignored). *)
(* --- surface constraints --- *)

let sc_exp = [| 0.25; 0.5; 1.0; 2.0 |]
let sc_k = [| -1.0; -0.5; -0.25; 0.0; 0.25; 0.5; 1.0 |]
let sc_u = [| -2.9; -2.7; -2.6; -2.5; -0.42; 0.0; 0.41 |]

let sc_grid u =
  let s = Risk_engine.Ssvi.decode sc_exp u in
  Array.map
    (fun t -> Array.map (fun k -> Risk_engine.Ssvi.iv s ~k ~t) sc_k)
    sc_exp

let sc_status rep name =
  let c =
    List.find
      (fun (c : Risk_engine.Surface_constraints.check) ->
        c.Risk_engine.Surface_constraints.name = name)
      rep.Risk_engine.Surface_constraints.checks
  in
  c.Risk_engine.Surface_constraints.status

let st_check = Alcotest.of_pp (fun fmt _ -> Format.pp_print_string fmt "st")

let test_sc_valid () =
  let rep =
    Risk_engine.Surface_constraints.validate_grid ~expiries:sc_exp ~k:sc_k
      ~iv:(sc_grid sc_u) ~spot:100. ~rate:0.02 ~div:0.01
  in
  Alcotest.check Alcotest.bool "valid" true
    rep.Risk_engine.Surface_constraints.valid;
  let s = Risk_engine.Ssvi.decode sc_exp sc_u in
  let gj = Risk_engine.Surface_constraints.gj_ok s in
  Alcotest.check Alcotest.string "gj" "gj-sufficient"
    gj.Risk_engine.Surface_constraints.name;
  Alcotest.check Alcotest.bool "gj-pass" true
    (gj.Risk_engine.Surface_constraints.status
   = Risk_engine.Surface_constraints.Pass)

let test_sc_structural () =
  let iv = sc_grid sc_u in
  iv.(1).(3) <- Float.nan;
  let rep =
    Risk_engine.Surface_constraints.validate_grid ~expiries:sc_exp ~k:sc_k ~iv
      ~spot:100. ~rate:0.02 ~div:0.01
  in
  Alcotest.check Alcotest.bool "invalid" false
    rep.Risk_engine.Surface_constraints.valid;
  Alcotest.check st_check "structural-fail" Risk_engine.Surface_constraints.Fail
    (sc_status rep "structural");
  Alcotest.check st_check "calendar-indet"
    Risk_engine.Surface_constraints.Indeterminate (sc_status rep "calendar")

let test_sc_calendar () =
  let iv = sc_grid sc_u in
  Array.iteri (fun i _ -> iv.(2).(i) <- iv.(2).(i) *. 0.3) iv.(2);
  let rep =
    Risk_engine.Surface_constraints.validate_grid ~expiries:sc_exp ~k:sc_k ~iv
      ~spot:100. ~rate:0.02 ~div:0.01
  in
  Alcotest.check Alcotest.bool "invalid" false
    rep.Risk_engine.Surface_constraints.valid;
  Alcotest.check st_check "calendar-fail" Risk_engine.Surface_constraints.Fail
    (sc_status rep "calendar")

let test_sc_shape () =
  (* IV spike at the top strike breaks strike-monotonicity *)
  let iv = sc_grid sc_u in
  iv.(1).(6) <- 5.0;
  let rep =
    Risk_engine.Surface_constraints.validate_grid ~expiries:sc_exp ~k:sc_k ~iv
      ~spot:100. ~rate:0.02 ~div:0.01
  in
  Alcotest.check st_check "mono-fail" Risk_engine.Surface_constraints.Fail
    (sc_status rep "monotonicity");
  (* sharp mid dip breaks convexity *)
  let iv2 = sc_grid sc_u in
  iv2.(0).(3) <- iv2.(0).(3) *. 0.2;
  let rep2 =
    Risk_engine.Surface_constraints.validate_grid ~expiries:sc_exp ~k:sc_k
      ~iv:iv2 ~spot:100. ~rate:0.02 ~div:0.01
  in
  Alcotest.check st_check "cvx-fail" Risk_engine.Surface_constraints.Fail
    (sc_status rep2 "convexity")

let test_sc_gj () =
  (* raw violating params: eta far above the rho-implied cap *)
  let holds, margin =
    Risk_engine.Surface_constraints.gj_at ~theta:1.0 ~rho:0.0 ~eta:10.0
      ~gamma:0.25
  in
  Alcotest.check Alcotest.bool "violated" false holds;
  Alcotest.check Alcotest.bool "neg-margin" true (margin < 0.)

(* --- calibration --- *)

let cal_exp = [| 0.25; 0.5; 1.0 |]
let cal_k = [| -0.75; -0.25; 0.0; 0.25; 0.75 |]
let cal_true_u = [| -2.9; -2.7; -2.55; -0.42; 0.0; 0.41 |]

let gauss st =
  let u1 = Float.max (Random.State.float st 1.0) 1e-300 in
  let u2 = Random.State.float st 1.0 in
  sqrt (-2. *. Float.log u1) *. Float.cos (2. *. Float.pi *. u2)

(** Noisy grids from a known surface; [drift] shifts the latent. *)
let synth_grids ~seed u noise =
  let st = Random.State.make [| seed |] in
  let s = Risk_engine.Ssvi.decode cal_exp u in
  List.map
    (fun t ->
      let k = Array.copy cal_k
      and iv =
        Array.map
          (fun kk -> Risk_engine.Ssvi.iv s ~k:kk ~t +. (gauss st *. noise))
          cal_k
      and w = Array.make (Array.length cal_k) 1. in
      { Risk_engine.Quotes.t; k; iv; w })
    (Array.to_list cal_exp)

let test_cal_recovery () =
  let grids = synth_grids ~seed:42 cal_true_u 0.002 in
  match Risk_engine.Ssvi_calibration.fit_day grids ~date:"2024-08-21" with
  | Risk_engine.Ssvi_calibration.Failed f ->
      Alcotest.fail ("fit failed: " ^ f.reason)
  | Risk_engine.Ssvi_calibration.Ok f ->
      Alcotest.check Alcotest.bool "converged" true f.converged;
      Alcotest.check Alcotest.bool "noise-level" true (f.fun_ < 1e-5);
      Alcotest.check Alcotest.bool "rmse" true (f.rmse_iv < 0.004);
      Alcotest.check Alcotest.bool "cold-start" false f.warm

let test_cal_history () =
  let drift i =
    Array.mapi
      (fun j x -> if j = 4 then x +. (0.02 *. float_of_int i) else x)
      cal_true_u
  in
  let days =
    List.init 3 (fun i ->
        ( "2024-08-2" ^ string_of_int (i + 1),
          synth_grids ~seed:(100 + i) (drift i) 0.001 ))
  in
  let outs = Risk_engine.Ssvi_calibration.fit_history days in
  Alcotest.check Alcotest.int "three-days" 3 (List.length outs);
  List.iteri
    (fun i o ->
      match o with
      | Risk_engine.Ssvi_calibration.Failed f ->
          Alcotest.fail ("day failed: " ^ f.reason)
      | Risk_engine.Ssvi_calibration.Ok f ->
          Alcotest.check Alcotest.bool "converged" true f.converged;
          Alcotest.check Alcotest.bool "warm-after-first" (i = 0 || f.warm) true;
          Alcotest.check Alcotest.bool "rmse" true (f.rmse_iv < 0.003))
    outs

let test_cal_json () =
  let grids = synth_grids ~seed:7 cal_true_u 0.001 in
  let f =
    match Risk_engine.Ssvi_calibration.fit_day grids ~date:"2024-08-21" with
    | Risk_engine.Ssvi_calibration.Ok f -> f
    | Risk_engine.Ssvi_calibration.Failed x ->
        Alcotest.fail ("fit failed: " ^ x.reason)
  in
  let j = Risk_engine.Ssvi_calibration.to_yojson [ f ] in
  let back = Risk_engine.Ssvi_calibration.of_yojson j in
  Alcotest.check Alcotest.int "one-fit" 1 (List.length back);
  let f2 = List.hd back in
  Alcotest.check Alcotest.string "date" f.date f2.date;
  Alcotest.check (Alcotest.float 1e-15) "fun" f.fun_ f2.fun_;
  Array.iteri
    (fun i x ->
      Alcotest.check (Alcotest.float 1e-15) "u" x
        f2.Risk_engine.Ssvi_calibration.u.(i))
    f.Risk_engine.Ssvi_calibration.u

let test_cal_recanon () =
  (* canonical refit of a synthetic fit: same common grid, tiny resample loss *)
  let grids = synth_grids ~seed:11 cal_true_u 0.001 in
  let f =
    match Risk_engine.Ssvi_calibration.fit_day grids ~date:"2024-08-21" with
    | Risk_engine.Ssvi_calibration.Ok f -> f
    | Risk_engine.Ssvi_calibration.Failed x ->
        Alcotest.fail ("fit failed: " ^ x.reason)
  in
  let canon_exp = [| 0.3; 0.75 |] and canon_k = [| -0.5; 0.0; 0.5 |] in
  let outs =
    Risk_engine.Ssvi_calibration.recanon [ f ] ~expiries:canon_exp ~k:canon_k
  in
  match outs with
  | [ Risk_engine.Ssvi_calibration.Ok g ] ->
      Alcotest.check Alcotest.int " expiries" 2
        (Array.length g.Risk_engine.Ssvi_calibration.expiries);
      Alcotest.check Alcotest.bool "resample-loss" true (g.rmse_iv < 0.002);
      (* decoded canonical surface matches the original on the new grid *)
      let s0 = Risk_engine.Ssvi.decode f.expiries f.u
      and s1 = Risk_engine.Ssvi.decode g.expiries g.u in
      Array.iter
        (fun t ->
          Array.iter
            (fun k ->
              let a = Risk_engine.Ssvi.iv s0 ~k ~t
              and b = Risk_engine.Ssvi.iv s1 ~k ~t in
              Alcotest.check (Alcotest.float 1e-3) "surface" a b)
            canon_k)
        canon_exp
  | _ -> Alcotest.fail "recanon failed"

let test_cal_failure () =
  (match Risk_engine.Ssvi_calibration.fit_day [] ~date:"2024-08-21" with
  | Risk_engine.Ssvi_calibration.Failed _ -> ()
  | Risk_engine.Ssvi_calibration.Ok _ -> Alcotest.fail "empty fit accepted");
  match
    Risk_engine.Ssvi_calibration.fit_day
      [ { Risk_engine.Quotes.t = 0.5; k = [||]; iv = [||]; w = [||] } ]
      ~date:"2024-08-21"
  with
  | Risk_engine.Ssvi_calibration.Failed _ -> ()
  | Risk_engine.Ssvi_calibration.Ok _ -> Alcotest.fail "empty expiry accepted"

(* --- pca latent --- *)

let plat_fits () =
  (* 5 fits over 2024-08-21..28 with the 08-27 fit missing -> 26->28 gap *)
  let dates =
    [ "2024-08-21"; "2024-08-22"; "2024-08-23"; "2024-08-26"; "2024-08-28" ]
  in
  List.mapi
    (fun i d ->
      let grids = synth_grids ~seed:(1000 + i) cal_true_u 0.001 in
      match Risk_engine.Ssvi_calibration.fit_day grids ~date:d with
      | Risk_engine.Ssvi_calibration.Ok f -> Risk_engine.Ssvi_calibration.Ok f
      | Risk_engine.Ssvi_calibration.Failed x ->
          Alcotest.fail ("fit failed: " ^ x.reason))
    dates

let test_plat_gaps () =
  let lat = Risk_engine.Pca_latent.of_fits (plat_fits ()) in
  (* 4 adjacent pairs, minus the 8-26->8-28 two-day gap *)
  Alcotest.check Alcotest.int "diffs" 3
    (Array.length lat.Risk_engine.Pca_latent.d_hist);
  Alcotest.check Alcotest.int "dropped" 1
    lat.Risk_engine.Pca_latent.n_gap_dropped;
  Alcotest.check Alcotest.string "last" "2024-08-26"
    lat.Risk_engine.Pca_latent.d_dates.(2)

let test_plat_pca () =
  let lat = Risk_engine.Pca_latent.of_fits (plat_fits ()) in
  let full =
    Risk_engine.Pca_latent.pca_fit lat.Risk_engine.Pca_latent.d_hist 0
  in
  Alcotest.check Alcotest.bool "explained" true
    (full.Risk_engine.Pca_latent.explained > 0.999);
  (* full-rank projection reconstructs *)
  let d = lat.Risk_engine.Pca_latent.d_hist.(0) in
  let r = Risk_engine.Pca_latent.project full d in
  Array.iteri
    (fun i x -> Alcotest.check (Alcotest.float 1e-9) "recon" x r.(i))
    d;
  (* truncation drops variance *)
  let k1 = Risk_engine.Pca_latent.pca_fit lat.Risk_engine.Pca_latent.d_hist 1 in
  Alcotest.check Alcotest.bool "residual" true
    (k1.Risk_engine.Pca_latent.residual_share
   >= full.Risk_engine.Pca_latent.residual_share);
  (* scores round-trip through loadings *)
  let sc = Risk_engine.Pca_latent.scores k1 d in
  Alcotest.check Alcotest.int "k" 1 (Array.length sc)

let test_plat_base () =
  let lat = Risk_engine.Pca_latent.of_fits (plat_fits ()) in
  let b = Risk_engine.Pca_latent.base_state lat ~as_of:"2024-08-26" in
  let u26 = lat.Risk_engine.Pca_latent.u_hist.(3) in
  Array.iteri
    (fun i x -> Alcotest.check (Alcotest.float 1e-15) "base" x b.(i))
    u26;
  Alcotest.check Alcotest.bool "diff-found" true
    (Risk_engine.Pca_latent.diff_of_date lat "2024-08-26" <> None);
  Alcotest.check Alcotest.bool "diff-missing" true
    (Risk_engine.Pca_latent.diff_of_date lat "2024-08-28" = None);
  match
    try Some (Risk_engine.Pca_latent.base_state lat ~as_of:"2024-08-01")
    with Invalid_argument _ -> None
  with
  | None -> ()
  | Some _ -> Alcotest.fail "base before first fit accepted"

(* --- vol engine end-to-end (synthetic book + Bootstrap) --- *)

(** Tiny EUR book: 100 shares + short 10 European calls. 41 daily closes (seeded
    walk), quotes fitted per day, Bootstrap vs Frozen comparison. *)
let e2e_bundle ~n_days ~seed =
  let st = Random.State.make [| seed |] in
  let t0 = Risk_core.Calendar.of_string "2024-08-21" in
  let dates =
    Array.init n_days (fun i ->
        Risk_core.Calendar.to_string (Risk_core.Calendar.add_business_days t0 i))
  in
  let rets = Array.init n_days (fun _ -> gauss st *. 0.01) in
  let s = ref 100. in
  let closes =
    Array.map
      (fun r ->
        s := !s *. exp r;
        !s)
      rets
  in
  let open Risk_core.Marketdata in
  let prices =
    Array.to_list
      (Array.mapi
         (fun i c ->
           {
             instrument_id = "EQ1";
             date = Risk_core.Calendar.of_string dates.(i);
             close = Risk_core.Money.decimal_of_string (Printf.sprintf "%.6f" c);
             currency = "EUR";
           })
         closes)
  in
  let fx =
    List.map
      (fun d ->
        {
          date = Risk_core.Calendar.of_string d;
          currency = "EUR";
          rate_to_eur = Risk_core.Money.decimal_of_string "1.0";
        })
      (Array.to_list dates)
  in
  let curves =
    List.concat_map
      (fun d ->
        List.map
          (fun (tenor, yrs) ->
            {
              date = Risk_core.Calendar.of_string d;
              curve_id = "SWAP:EUR";
              tenor;
              tenor_years = yrs;
              zero_rate = 0.02;
            })
          Risk_core.Marketdata.tenors)
      (Array.to_list dates)
  in
  {
    prices;
    fx;
    curves;
    vols = [ { instrument_id = "EQ1"; atm_vol_30d = 0.3 } ];
    spreads = [];
    dividends = [ { instrument_id = "EQ1"; dividend_yield = 0.01 } ];
  }

let e2e_inputs (bundle : Risk_core.Marketdata.bundle) fits =
  let n_days = List.length bundle.Risk_core.Marketdata.prices in
  let open Risk_core in
  let und : Refdata.instrument_record =
    {
      instrument_id = "EQ1";
      inst_type = Refdata.Equity;
      currency = "EUR";
      terms =
        [
          ("issuer", `String "EQ1");
          ("sector", `String "equity");
          ("country", `String "n/a");
        ];
      overlay = false;
      base_instrument_id = None;
    }
  and opt : Refdata.instrument_record =
    {
      instrument_id = "OPT1";
      inst_type = Refdata.Listed_option;
      currency = "EUR";
      terms =
        [
          ("underlying_instrument_id", `String "EQ1");
          ("strike", `Float 100.0);
          ("expiry", `String "2025-02-20");
          ("call_put", `String "CALL");
          ("style", `String "EUROPEAN");
          ("multiplier", `Float 1.0);
        ];
      overlay = false;
      base_instrument_id = None;
    }
  in
  let holdings =
    [
      {
        Holdings.instrument_id = "EQ1";
        quantity = Money.decimal_of_string "100";
        market_value_local = Money.decimal_of_string "0";
        currency = "EUR";
        price = None;
        raw_identifier = "";
        raw_identifier_type = "";
      };
      {
        Holdings.instrument_id = "OPT1";
        quantity = Money.decimal_of_string "-10";
        market_value_local = Money.decimal_of_string "0";
        currency = "EUR";
        price = None;
        raw_identifier = "";
        raw_identifier_type = "";
      };
    ]
  in
  let as_of =
    Risk_core.Calendar.add_business_days
      (Risk_core.Calendar.of_string "2024-08-21")
      (n_days - 1)
  in
  ( {
      Risk_engine.Run.holdings;
      instruments = [ ("EQ1", und); ("OPT1", opt) ];
      bundle;
      as_of;
      base_currency = "EUR";
      row_portfolios = None;
      surf_fits = [ ("EQ1", fits) ];
    },
    as_of )

let e2e_fits dates =
  List.mapi
    (fun i d ->
      let grids = synth_grids ~seed:(2000 + i) cal_true_u 0.001 in
      match Risk_engine.Ssvi_calibration.fit_day grids ~date:d with
      | Risk_engine.Ssvi_calibration.Ok f -> f
      | Risk_engine.Ssvi_calibration.Failed x ->
          Alcotest.fail ("e2e fit failed: " ^ x.reason))
    dates

let e2e_config vol =
  let c = Risk_engine.Config.default in
  {
    c with
    Risk_engine.Config.method_ = Risk_engine.Config.Historical;
    confidences = [ 0.99 ];
    horizons = [ 1 ];
    history_days = 30;
    n_scenarios = 1000;
    vol_model = vol;
    vol_pcs = 0;
    vol_universe =
      (match vol with Risk_engine.Config.Frozen -> [] | _ -> [ "EQ1" ]);
  }

let e2e_var res =
  let r =
    List.find
      (fun (x : Risk_engine.Run.result_row) ->
        x.measure = "var"
        && List.assoc_opt "confidence" x.slice = Some (`Float 0.99))
      res.Risk_engine.Run.rows
  in
  r.value

let test_e2e_bootstrap () =
  let n_days = 41 in
  let bundle = e2e_bundle ~n_days ~seed:99 in
  let dates =
    List.init n_days (fun i ->
        Risk_core.Calendar.to_string
          (Risk_core.Calendar.add_business_days
             (Risk_core.Calendar.of_string "2024-08-21")
             i))
  in
  (* fits only for the first 30 close dates -> last 11 scenarios fall back *)
  let fits = e2e_fits (List.filteri (fun i _ -> i < 30) dates) in
  let inputs, _ = e2e_inputs bundle fits in
  let frozen =
    Risk_engine.Run.run_engine inputs (e2e_config Risk_engine.Config.Frozen) ()
  in
  let boot =
    Risk_engine.Run.run_engine inputs
      (e2e_config Risk_engine.Config.Bootstrap)
      ()
  in
  let vf = e2e_var frozen and vb = e2e_var boot in
  Alcotest.check Alcotest.bool "var-positive" true (vf > 0. && vb > 0.);
  (* vol shocks move the short-call book *)
  Alcotest.check Alcotest.bool "vol-matters" true
    (abs_float (vb -. vf) > 1e-6 *. vf);
  let diag = boot.Risk_engine.Run.diagnostics in
  Alcotest.check Alcotest.bool "vol-diag" true
    (List.assoc_opt "vol_model" diag = Some (`String "bootstrap"));
  Alcotest.check Alcotest.bool "fallback-counted" true
    (match List.assoc_opt "vol_fallback_scenarios" diag with
    | Some (`Int n) -> n = 11
    | _ -> false)

(* --- american accuracy: BAW vs CRR binomial reference --- *)

(** Cox-Ross-Rubinstein American pricer (reference only: O(n^2), too slow for
    scenarios). Continuous yield, n steps. *)
let crr_amer ~s ~k ~t ~r ~q ~sigma ~call ~n =
  let dt = t /. float_of_int n in
  let up = exp (sigma *. sqrt dt) in
  let d = 1. /. up in
  let disc = exp (-.r *. dt) in
  let p = (exp ((r -. q) *. dt) -. d) /. (up -. d) in
  let v =
    Array.init (n + 1) (fun i ->
        let st = s *. (up ** float_of_int i) *. (d ** float_of_int (n - i)) in
        if call then Float.max (st -. k) 0. else Float.max (k -. st) 0.)
  in
  for j = n - 1 downto 0 do
    for i = 0 to j do
      let st = s *. (up ** float_of_int i) *. (d ** float_of_int (j - i)) in
      let hold = disc *. ((p *. v.(i + 1)) +. ((1. -. p) *. v.(i))) in
      let exer =
        if call then Float.max (st -. k) 0. else Float.max (k -. st) 0.
      in
      v.(i) <- Float.max hold exer
    done
  done;
  v.(0)

(* --- american shootout: BAW vs Bjerksund-Stensland 2002 vs CRR --- *)

let test_amer_accuracy () =
  (* Phi2 quadrature goldens (exact values) *)
  Alcotest.check (Alcotest.float 1e-9) "phi2-000" 0.25
    (Risk_engine.Options.phi2 0. 0. 0.);
  Alcotest.check (Alcotest.float 1e-9) "phi2-005" (1. /. 3.)
    (Risk_engine.Options.phi2 0. 0. 0.5);
  (* production vector paths agree with the scalar kernel exactly *)
  let ss = [| 400.; 522.35; 600. |] and rr = [| 0.0; 0.03; 0.05 |] in
  let bb = [| -0.25; -0.01; 0.035 |] and sg = [| 0.2; 0.5; 0.8 |] in
  List.iter
    (fun call ->
      let v1 =
        Risk_engine.Options.bs2002 ~s:ss ~k:500. ~t:0.5 ~r:rr ~b:bb ~sigma:0.4
          ~call
      and vv =
        Risk_engine.Options.bs2002_v ~s:ss ~k:500. ~t:0.5 ~r:rr ~b:bb ~sigma:sg
          ~call
      in
      Array.iteri
        (fun i x ->
          let ref_ =
            Risk_engine.Options.bs2002_1 ~s:ss.(i) ~k:500. ~t:0.5 ~r:rr.(i)
              ~b:bb.(i) ~sigma:0.4 ~call
          in
          Alcotest.check (Alcotest.float 1e-12) "vec-scalar" ref_ x;
          let refv =
            Risk_engine.Options.bs2002_1 ~s:ss.(i) ~k:500. ~t:0.5 ~r:rr.(i)
              ~b:bb.(i) ~sigma:sg.(i) ~call
          in
          Alcotest.check (Alcotest.float 1e-12) "vecsig-scalar" refv vv.(i))
        v1)
    [ true; false ];
  Alcotest.check (Alcotest.float 1e-9) "phi2-110"
    (Risk_engine.Options.ndtr 1. ** 2.)
    (Risk_engine.Options.phi2 1. 1. 0.);
  Alcotest.check (Alcotest.float 1e-12) "phi2-sym"
    (Risk_engine.Options.phi2 0.7 (-0.4) 0.3)
    (Risk_engine.Options.phi2 (-0.4) 0.7 0.3);
  (* quadrature path (|rho| >= 0.925): Phi2(0,0,rho) = 1/4 + asin(rho)/2pi *)
  Alcotest.check (Alcotest.float 1e-9) "phi2-quad"
    (0.25 +. (asin 0.99 /. (2. *. Float.pi)))
    (Risk_engine.Options.phi2 0. 0. 0.99);
  let s, r, q = (522.35, 0.04, 0.005) in
  let n = 1000 in
  let worst = ref 0. and worst_at = ref ("", 0., 0., 0.) in
  let rows = ref [] in
  List.iter
    (fun call ->
      List.iter
        (fun sigma ->
          List.iter
            (fun t ->
              List.iter
                (fun m ->
                  let k = s *. m in
                  let baw =
                    (Risk_engine.Options.baw ~s:[| s |] ~k ~t ~r:[| r |]
                       ~b:[| r -. q |]
                       ~sigma ~call).(0)
                  in
                  let ref_ = crr_amer ~s ~k ~t ~r ~q ~sigma ~call ~n in
                  let scale = Float.max ref_ (0.01 *. s) in
                  let err = abs_float (baw -. ref_) /. scale in
                  if err > !worst then (
                    worst := err;
                    worst_at := ((if call then "C" else "P"), sigma, t, m));
                  rows :=
                    Printf.sprintf
                      "%s sig=%.1f T=%.2f K/S=%.2f baw=%.4f crr=%.4f err=%.4f%%"
                      (if call then "C" else "P")
                      sigma t m baw ref_ (100. *. err)
                    :: !rows)
                [ 0.7; 0.85; 1.0; 1.15 ])
            [ 0.08; 0.5 ])
        [ 0.4; 0.8 ])
    [ true; false ];
  List.iter (fun l -> Printf.printf "  amer %s\n" l) (List.rev !rows);
  let tag =
   fun (c, sg, t, m) -> Printf.sprintf "%s sig=%.1f T=%.2f K/S=%.2f" c sg t m
  in
  Printf.printf "  amer worst: %.4f%% at %s\n" (100. *. !worst) (tag !worst_at);
  Alcotest.check Alcotest.bool "baw-within-2pct" true (!worst < 0.02);
  (* hostile grid: very short-dated, deep ITM, high dividend yield.
     Three-way BAW vs BS2002 vs CRR; pre-registered rule: BS replaces BAW
     only if it wins clearly where BAW is materially wrong. *)
  let wbaw = ref 0. and wbs = ref 0. in
  let wat_baw = ref ("", 0., 0., 0.) and wat_bs = ref ("", 0., 0., 0.) in
  List.iter
    (fun call ->
      List.iter
        (fun sigma ->
          List.iter
            (fun (t, qq) ->
              List.iter
                (fun m ->
                  let k = s *. m in
                  let b = r -. qq in
                  let baw =
                    (Risk_engine.Options.baw ~s:[| s |] ~k ~t ~r:[| r |]
                       ~b:[| b |] ~sigma ~call).(0)
                  in
                  let bs =
                    Risk_engine.Options.bs2002_1 ~s ~k ~t ~r ~b ~sigma ~call
                  in
                  let ref_ = crr_amer ~s ~k ~t ~r ~q:qq ~sigma ~call ~n in
                  let scale = Float.max ref_ (0.01 *. s) in
                  let eb = abs_float (baw -. ref_) /. scale
                  and es = abs_float (bs -. ref_) /. scale in
                  if eb > !wbaw then (
                    wbaw := eb;
                    wat_baw := ((if call then "C" else "P"), sigma, t, m));
                  if es > !wbs then (
                    wbs := es;
                    wat_bs := ((if call then "C" else "P"), sigma, t, m));
                  Printf.printf
                    "  hostile %s sig=%.1f q=%.2f T=%.2f K/S=%.2f baw=%.4f \
                     bs=%.4f crr=%.4f eb=%.4f%% es=%.4f%%\n"
                    (if call then "C" else "P")
                    sigma qq t m baw bs ref_ (100. *. eb) (100. *. es))
                [ 0.6; 0.8; 1.2 ])
            [ (0.02, 0.01); (0.08, 0.01); (0.02, 0.08); (0.5, 0.08) ])
        [ 0.3; 0.6 ])
    [ true; false ];
  Printf.printf "  hostile baw worst: %.4f%% at %s\n" (100. *. !wbaw)
    (tag !wat_baw);
  Printf.printf "  hostile bs  worst: %.4f%% at %s\n" (100. *. !wbs)
    (tag !wat_bs);
  (* 2026-10 shootout verdict: neither dominates; both < 1.3%. BAW stays
     the production model (already vectorized in option_price_v); BS-2002
     remains here as the challenger reference. *)
  Alcotest.check Alcotest.bool "baw-hostile" true (!wbaw < 0.02);
  Alcotest.check Alcotest.bool "bs-hostile" true (!wbs < 0.02);
  (* abyss grid: book envelope (q to 25%, r to 0%, T to 3y). CRR steps
     grow with maturity to hold the reference error down. *)
  let wab = ref 0. and wsb = ref 0. in
  let wat_ab = ref "" and wat_sb = ref "" in
  (* BAW is only defined for r > 0 (paper assumption; at r = 0 its kk term
     is 0/0 and our fallback silently returns European, missing the entire
     early-exercise premium). Tracked separately so the suite enshrines
     the domain, not the failure. *)
  let wab_pos = ref 0. in
  let atag c sg r qq t m =
    Printf.sprintf "%s sig=%.2f r=%.2f q=%.2f T=%.2f K/S=%.2f" c sg r qq t m
  in
  List.iter
    (fun call ->
      List.iter
        (fun sigma ->
          List.iter
            (fun (t, r, qq) ->
              let ndeep = if t >= 1. then 2000 else 1000 in
              List.iter
                (fun m ->
                  let k = s *. m in
                  let b = r -. qq in
                  let baw =
                    (Risk_engine.Options.baw ~s:[| s |] ~k ~t ~r:[| r |]
                       ~b:[| b |] ~sigma ~call).(0)
                  in
                  let bs =
                    Risk_engine.Options.bs2002_1 ~s ~k ~t ~r ~b ~sigma ~call
                  in
                  let ref_ = crr_amer ~s ~k ~t ~r ~q:qq ~sigma ~call ~n:ndeep in
                  let scale = Float.max ref_ (0.01 *. s) in
                  let eb = abs_float (baw -. ref_) /. scale
                  and es = abs_float (bs -. ref_) /. scale in
                  if eb > !wab then (
                    wab := eb;
                    wat_ab := atag (if call then "C" else "P") sigma r qq t m);
                  if r > 0.01 then if eb > !wab_pos then wab_pos := eb;
                  if es > !wsb then (
                    wsb := es;
                    wat_sb := atag (if call then "C" else "P") sigma r qq t m);
                  Printf.printf
                    "  abyss %s sig=%.2f r=%.2f q=%.2f T=%.2f K/S=%.2f \
                     baw=%.4f bs=%.4f crr=%.4f eb=%.4f%% es=%.4f%%\n"
                    (if call then "C" else "P")
                    sigma r qq t m baw bs ref_ (100. *. eb) (100. *. es))
                [ 0.6; 0.8; 1.0 ])
            [
              (1.0, 0.02, 0.06);
              (3.0, 0.02, 0.06);
              (1.0, 0.0, 0.15);
              (3.0, 0.0, 0.15);
              (1.0, 0.0, 0.25);
              (3.0, 0.0, 0.25);
            ])
        [ 0.3; 0.5 ])
    [ true; false ];
  Printf.printf "  abyss baw worst: %.4f%% at %s\n" (100. *. !wab) !wat_ab;
  Printf.printf "  abyss baw worst (r>0): %.4f%%\n" (100. *. !wab_pos);
  Printf.printf "  abyss bs  worst: %.4f%% at %s\n" (100. *. !wsb) !wat_sb;
  Alcotest.check Alcotest.bool "baw-in-domain" true (!wab_pos < 0.02);
  Alcotest.check Alcotest.bool "bs-abyss" true (!wsb < 0.02)

let find_reference () =
  let exe_dir = try Filename.dirname Sys.executable_name with _ -> "." in
  let exe_dir =
    if Filename.is_relative exe_dir then Filename.concat (Sys.getcwd ()) exe_dir
    else exe_dir
  in
  let cands =
    [
      "fixtures/ssvi-cal-v1/scipy_reference.json";
      "../fixtures/ssvi-cal-v1/scipy_reference.json";
      Filename.concat exe_dir
        "../../../fixtures/ssvi-cal-v1/scipy_reference.json";
    ]
  in
  let with_env =
    match Sys.getenv_opt "RISK_AI_FIXTURES" with
    | None -> []
    | Some d -> [ Filename.concat d "../ssvi-cal-v1/scipy_reference.json" ]
  in
  let rec go = function
    | [] -> None
    | p :: rest -> if Sys.file_exists p then Some p else go rest
  in
  go (with_env @ cands)

let test_optim_rosenbrock () =
  (* sanity: classic Rosenbrock minimum at (1,1) *)
  let f x =
    let a = 1. -. x.(0) and b = x.(1) -. (x.(0) *. x.(0)) in
    (a *. a) +. (100. *. b *. b)
  in
  let r = Optim.nelder_mead f [| -1.2; 1.0 |] in
  Alcotest.check Alcotest.bool "converged" true r.Optim.converged;
  Alcotest.check (Alcotest.float 1e-6) "fmin" 0. r.Optim.f;
  Alcotest.check (Alcotest.float 1e-4) "x0" 1. r.Optim.x.(0);
  Alcotest.check (Alcotest.float 1e-4) "x1" 1. r.Optim.x.(1)

let test_optim_ssvi_scipy () =
  match find_reference () with
  | None ->
      print_endline "skip ssvi-vs-scipy: scipy_reference.json not found";
      Alcotest.skip ()
  | Some ref_path ->
      let open Yojson.Basic.Util in
      let j = Yojson.Basic.from_file ref_path in
      let exp =
        j |> member "expiries" |> to_list |> List.map to_number |> Array.of_list
      and k =
        j |> member "k_grid" |> to_list |> List.map to_number |> Array.of_list
      and obs =
        j |> member "obs_iv" |> to_list
        |> List.map (fun r ->
               r |> to_list |> List.map to_number |> Array.of_list)
        |> Array.of_list
      in
      let atm = j |> member "from_atm" in
      let u0 =
        atm |> member "u0" |> to_list |> List.map to_number |> Array.of_list
      in
      let tight = atm |> member "scipy_nelder_mead_tight" in
      let ref_fun = tight |> member "fun" |> to_number
      and ref_u =
        tight |> member "u" |> to_list |> List.map to_number |> Array.of_list
      in
      let obj u =
        let s = Ssvi.decode exp u in
        let acc = ref 0. and n = ref 0 in
        Array.iteri
          (fun j t ->
            Array.iteri
              (fun i kk ->
                let d = Ssvi.iv s ~k:kk ~t -. obs.(j).(i) in
                acc := !acc +. (d *. d);
                incr n)
              k)
          exp;
        !acc /. float_of_int !n
      in
      (* formula cross-check, independent of our optimizer: OCaml objective
         evaluated at scipy's optimum reproduces scipy's reported fun *)
      Alcotest.check (Alcotest.float 1e-12) "formula-matches-scipy" ref_fun
        (obj ref_u);
      let r =
        Optim.nelder_mead ~maxiter:20000 ~xatol:1e-10 ~fatol:1e-14 obj u0
      in
      Alcotest.check Alcotest.bool "converged" true r.Optim.converged;
      Alcotest.check (Alcotest.float 1e-12) "matches-scipy" ref_fun r.Optim.f;
      Alcotest.check Alcotest.bool "beats-or-matches" true
        (r.Optim.f <= ref_fun *. 1.000001);
      (* decoded optimum is admissible and fits to noise level *)
      let s = Ssvi.decode exp r.Optim.x in
      Alcotest.check Alcotest.bool "rho" true (abs_float s.Ssvi.rho < 1.);
      Alcotest.check Alcotest.bool "rmse-noise-level" true
        (sqrt r.Optim.f < 0.002)

(* --- ssvi --- *)

let ssvi_exp = [| 0.0822; 0.25; 0.5; 1.0; 2.0 |]

let test_ssvi_atm () =
  (* w(0,th) = th exactly, for any admissible surface *)
  let u = [| 0.5; -0.3; 0.1; 0.0; 0.2; 0.4; -0.1; 0.3 |] in
  let s = Ssvi.decode ssvi_exp u in
  Array.iteri
    (fun j _ ->
      let th = s.Ssvi.theta.(j) in
      let phi = Ssvi.phi_of ~theta:th ~eta:s.Ssvi.eta ~gamma:s.Ssvi.gamma in
      let w = Ssvi.w_of ~k:0. ~theta:th ~rho:s.Ssvi.rho ~phi in
      Alcotest.check eps "atm-identity" th w;
      let v = Ssvi.iv s ~k:0. ~t:ssvi_exp.(j) in
      Alcotest.check eps "atm-iv" (sqrt (th /. ssvi_exp.(j))) v)
    ssvi_exp

let test_ssvi_bounds () =
  (* extreme latent states stay strictly admissible, finite, positive *)
  let latents =
    [
      [| 30.; 30.; 30.; 30.; 30.; 30.; 30.; 30. |];
      [| -30.; -30.; -30.; -30.; -30.; -30.; -30.; -30. |];
      [| 5.; -5.; 5.; -5.; 5.; 10.; -10.; 10. |];
    ]
  in
  List.iter
    (fun u ->
      let s = Ssvi.decode ssvi_exp u in
      Alcotest.check Alcotest.bool "rho<1" true (abs_float s.Ssvi.rho < 1.);
      Alcotest.check Alcotest.bool "gamma-range" true
        (s.Ssvi.gamma > 0. && s.Ssvi.gamma < 0.5);
      let eta_max = 2. /. (1. +. abs_float s.Ssvi.rho) in
      Alcotest.check Alcotest.bool "eta-cap" true
        (s.Ssvi.eta > 0. && s.Ssvi.eta < eta_max);
      for j = 1 to Array.length ssvi_exp - 1 do
        Alcotest.check Alcotest.bool "theta-incr" true
          (s.Ssvi.theta.(j) > s.Ssvi.theta.(j - 1))
      done;
      let ks = [| -2.; -0.5; 0.; 0.5; 2. |] in
      Array.iter
        (fun k ->
          Array.iter
            (fun t ->
              let v = Ssvi.iv s ~k ~t in
              Alcotest.check Alcotest.bool "finite-pos" true
                (Float.is_finite v && v > 0.))
            ssvi_exp)
        ks)
    latents

let test_ssvi_roundtrip () =
  let u = [| 0.5; -0.3; 0.1; 0.0; 0.2; 1.2; -0.7; 0.9 |] in
  let s = Ssvi.decode ssvi_exp u in
  let u2 = Ssvi.encode s in
  Array.iteri
    (fun i x -> Alcotest.check (Alcotest.float 1e-9) "latent" x u2.(i))
    u;
  let s2 = Ssvi.decode ssvi_exp u2 in
  Alcotest.check eps "rho" s.Ssvi.rho s2.Ssvi.rho;
  Alcotest.check eps "eta" s.Ssvi.eta s2.Ssvi.eta

(* --- stress panel (contract v1 loader) --- *)

let sp_meta_csv =
  "series_id,name,family,currency,unit,freq,adjustment,source,quote_convention\n\
   IDX:A,A index,equity_index,USD,index_level,D,synthetic,test,\n\
   IDX:B,B index,equity_index,EUR,index_level,D,synthetic,test,\n"

let sp_panel_csv =
  "date,series_id,value,currency,unit\n\
   2024-01-02,IDX:A,100,USD,index_level\n\
   2024-01-02,IDX:B,50,EUR,index_level\n\
   2024-01-03,IDX:A,110,USD,index_level\n\
   2024-01-04,IDX:A,121,USD,index_level\n\
   2024-01-04,IDX:B,55,EUR,index_level\n"

let sp_manifest = {|{"contract_version":1,"vintage":"test-v1"}|}

let sp_panel () =
  Stress_panel.of_csv_strings ~panel_csv:sp_panel_csv ~meta_csv:sp_meta_csv
    ~manifest_json:sp_manifest

let sp_rejects what f =
  match
    try
      ignore (f ());
      None
    with Stress_panel.Panel_error _ -> Some ()
  with
  | Some () -> ()
  | None -> Alcotest.fail ("accepted bad panel: " ^ what)

let test_sp_load_align () =
  let p = sp_panel () in
  Alcotest.check Alcotest.string "vintage" "test-v1" p.Stress_panel.vintage;
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "ids" [ "IDX:A"; "IDX:B" ]
    (Stress_panel.series_ids p);
  let dates, mat =
    Stress_panel.aligned p [ "IDX:A"; "IDX:B" ]
      ~policy:Stress_panel.Intersection
  in
  Alcotest.check Alcotest.int "intersection-n" 2 (Array.length dates);
  Alcotest.check eps "a0" 100. mat.(0).(0);
  Alcotest.check eps "b1" 55. mat.(1).(1);
  let dates, mat =
    Stress_panel.aligned p [ "IDX:A"; "IDX:B" ] ~policy:Stress_panel.Union_ffill
  in
  Alcotest.check Alcotest.int "union-n" 3 (Array.length dates);
  Alcotest.check eps "ffill" 50. mat.(1).(1);
  Alcotest.check eps "union-last" 55. mat.(2).(1)

let test_sp_rejects () =
  let mk panel_csv =
   fun () ->
    Stress_panel.of_csv_strings ~panel_csv ~meta_csv:sp_meta_csv
      ~manifest_json:sp_manifest
  in
  sp_rejects "duplicate"
    (mk (sp_panel_csv ^ "2024-01-02,IDX:A,101,USD,index_level\n"));
  sp_rejects "unknown-series"
    (mk
       "date,series_id,value,currency,unit\n\
        2024-01-02,IDX:Z,1,USD,index_level\n");
  sp_rejects "nan"
    (mk
       "date,series_id,value,currency,unit\n\
        2024-01-02,IDX:A,nan,USD,index_level\n");
  sp_rejects "ccy-mismatch"
    (mk
       "date,series_id,value,currency,unit\n\
        2024-01-02,IDX:A,1,EUR,index_level\n");
  sp_rejects "version2" (fun () ->
      Stress_panel.of_csv_strings ~panel_csv:sp_panel_csv ~meta_csv:sp_meta_csv
        ~manifest_json:{|{"contract_version":2,"vintage":"x"}|});
  sp_rejects "leading-gap" (fun () ->
      let p' =
        Stress_panel.of_csv_strings
          ~panel_csv:
            "date,series_id,value,currency,unit\n\
             2024-01-02,IDX:A,100,USD,index_level\n\
             2024-01-03,IDX:B,50,EUR,index_level\n"
          ~meta_csv:sp_meta_csv ~manifest_json:sp_manifest
      in
      Stress_panel.aligned p' [ "IDX:A"; "IDX:B" ]
        ~policy:Stress_panel.Union_ffill)

let test_sp_synthetic_smoke () =
  let dir = "fixtures/stress-synthetic-v1" in
  if Sys.file_exists (Filename.concat dir "series_panel.csv") then (
    let p = Stress_panel.load_dir dir in
    let ids = Stress_panel.series_ids p in
    Alcotest.check Alcotest.bool "many-series" true (List.length ids >= 30);
    Alcotest.check Alcotest.bool "has-spx" true (List.mem "IDX:SPX" ids);
    let dates, mat =
      Stress_panel.aligned p
        [ "IDX:SPX"; "IDX:SXXP"; "VOL:VIX" ]
        ~policy:Stress_panel.Intersection
    in
    Alcotest.check Alcotest.bool "aligned-rows" true (Array.length dates > 500);
    Alcotest.check Alcotest.bool "finite" true
      (let ok = ref true in
       Array.iter
         (fun r ->
           Array.iter (fun v -> if not (Float.is_finite v) then ok := false) r)
         mat;
       !ok))

(* --- macro factors (P2 primitives) --- *)

let eps9 = Alcotest.float 1e-9

let fx_meta =
  "series_id,name,family,currency,unit,freq,adjustment,source,quote_convention\n\
   IDX:A,A,equity_index,USD,index_level,D,synthetic,test,\n\
   IDX:B,B,equity_index,EUR,index_level,D,synthetic,test,\n\
   YLD:X:S,X short,rates,USD,yield,D,synthetic,test,\n\
   YLD:X:L,X long,rates,USD,yield,D,synthetic,test,\n\
   SPRD:S,S,credit,USD,spread,D,synthetic,test,\n\
   VOL:V,V,vol,USD,vol_pct,D,synthetic,test,\n\
   VOL:W,W,vol,USD,vol_pct,D,synthetic,test,\n"

let fx_panel =
  let rows =
    [
      ( "2024-01-02",
        [
          ("IDX:A", "100", "USD", "index_level");
          ("IDX:B", "50", "EUR", "index_level");
          ("YLD:X:S", "0.010", "USD", "yield");
          ("YLD:X:L", "0.020", "USD", "yield");
          ("SPRD:S", "0.010", "USD", "spread");
          ("VOL:V", "10", "USD", "vol_pct");
          ("VOL:W", "20", "USD", "vol_pct");
        ] );
      ( "2024-01-03",
        [
          ("IDX:A", "110", "USD", "index_level");
          ("IDX:B", "50", "EUR", "index_level");
          ("YLD:X:S", "0.011", "USD", "yield");
          ("YLD:X:L", "0.022", "USD", "yield");
          ("SPRD:S", "0.012", "USD", "spread");
          ("VOL:V", "12", "USD", "vol_pct");
          ("VOL:W", "40", "USD", "vol_pct");
        ] );
      ( "2024-01-04",
        [
          ("IDX:A", "121", "USD", "index_level");
          ("IDX:B", "55", "EUR", "index_level");
          ("YLD:X:S", "0.013", "USD", "yield");
          ("YLD:X:L", "0.026", "USD", "yield");
          ("SPRD:S", "0.015", "USD", "spread");
          ("VOL:V", "11", "USD", "vol_pct");
          ("VOL:W", "22", "USD", "vol_pct");
        ] );
      ( "2024-01-05",
        [
          ("IDX:A", "133.1", "USD", "index_level");
          ("IDX:B", "60.5", "EUR", "index_level");
          ("YLD:X:S", "0.012", "USD", "yield");
          ("YLD:X:L", "0.024", "USD", "yield");
          ("SPRD:S", "0.014", "USD", "spread");
          ("VOL:V", "15", "USD", "vol_pct");
          ("VOL:W", "45", "USD", "vol_pct");
        ] );
    ]
  in
  "date,series_id,value,currency,unit\n"
  ^ String.concat ""
      (List.concat_map
         (fun (d, cells) ->
           List.map
             (fun (sid, v, ccy, unit) ->
               Printf.sprintf "%s,%s,%s,%s,%s\n" d sid v ccy unit)
             cells)
         rows)

let fx_panel_obj () =
  Stress_panel.of_csv_strings ~panel_csv:fx_panel ~meta_csv:fx_meta
    ~manifest_json:sp_manifest

let fx_spec id construct ret_type = Factors.spec_of id "test" construct ret_type

let fx_rejects what f =
  match
    try
      ignore (f ());
      None
    with Factors.Factor_error _ -> Some ()
  with
  | Some () -> ()
  | None -> Alcotest.fail ("accepted bad factor spec: " ^ what)

let test_fx_weighted () =
  let p = fx_panel_obj () in
  let spec =
    fx_spec "F1"
      (Factors.Weighted
         { constituents = [ "IDX:A"; "IDX:B" ]; weights = [ 0.5; 0.5 ] })
      Factors.Simple
  in
  let dates, col = Factors.build_one p spec in
  Alcotest.check Alcotest.int "n" 3 (Array.length dates);
  Alcotest.check eps "w0" 0.05 col.(0);
  Alcotest.check eps "w1" 0.1 col.(1);
  Alcotest.check eps "w2" 0.1 col.(2);
  let spec_log =
    fx_spec "F1"
      (Factors.Weighted { constituents = [ "IDX:A" ]; weights = [ 2. ] })
      Factors.Log_return
  in
  let _, col = Factors.build_one p spec_log in
  Alcotest.check eps "log-norm-weights" (Float.log 1.1) col.(0)

let test_fx_curve_pc () =
  let p = fx_panel_obj () in
  let spec =
    fx_spec "F1"
      (Factors.Curve_pc { series_ids = [ "YLD:X:S"; "YLD:X:L" ]; pc_index = 0 })
      Factors.Diff
  in
  let _, col = Factors.build_one p spec in
  (* diffs [1,2,-1]bp and [2,4,-2]bp: PC1 = (1,2)/sqrt(5), scores = d * sqrt(5) *)
  Alcotest.check eps9 "pc0" (0.001 *. sqrt 5.) col.(0);
  Alcotest.check eps9 "pc1" (0.002 *. sqrt 5.) col.(1);
  Alcotest.check eps9 "pc2" (-0.001 *. sqrt 5.) col.(2);
  fx_rejects "pc-oob" (fun () ->
      Factors.build_one p
        (fx_spec "F1"
           (Factors.Curve_pc { series_ids = [ "YLD:X:S" ]; pc_index = 1 })
           Factors.Diff))

let test_fx_diff_ratio_lag_z () =
  let p = fx_panel_obj () in
  let _, col =
    Factors.build_one p
      (fx_spec "F1" (Factors.Diff_series "SPRD:S") Factors.Diff)
  in
  Alcotest.check eps "d0" 0.002 col.(0);
  Alcotest.check eps "d2" (-0.001) col.(2);
  let _, col =
    Factors.build_one p
      (fx_spec "F1"
         (Factors.Ratio_series { numerator = "VOL:V"; denominator = "VOL:W" })
         Factors.Diff)
  in
  Alcotest.check eps "r0" 0.5 col.(0);
  Alcotest.check eps9 "r3" (15. /. 45.) col.(3);
  let base = fx_spec "F1" (Factors.Diff_series "SPRD:S") Factors.Diff in
  let _, col_lag = Factors.build_one p { base with drop_leading = 1 } in
  Alcotest.check Alcotest.int "lag-n" 2 (Array.length col_lag);
  Alcotest.check eps "lag0" 0.003 col_lag.(0);
  let _, col_z = Factors.build_one p { base with zscore = true } in
  let mean = Array.fold_left ( +. ) 0. col_z /. 3. in
  Alcotest.check eps9 "z-mean" 0. mean

let test_fx_rejects () =
  let p = fx_panel_obj () in
  fx_rejects "weights-mismatch" (fun () ->
      Factors.build_one p
        (fx_spec "F1"
           (Factors.Weighted
              { constituents = [ "IDX:A"; "IDX:B" ]; weights = [ 1. ] })
           Factors.Simple));
  fx_rejects "weights-zero-sum" (fun () ->
      Factors.build_one p
        (fx_spec "F1"
           (Factors.Weighted { constituents = [ "IDX:A" ]; weights = [ 0. ] })
           Factors.Simple));
  fx_rejects "weighted-diff" (fun () ->
      Factors.build_one p
        (fx_spec "F1"
           (Factors.Weighted { constituents = [ "IDX:A" ]; weights = [ 1. ] })
           Factors.Diff));
  fx_rejects "not-in-hierarchy" (fun () ->
      Factors.build_panel p
        [ fx_spec "NOPE" (Factors.Diff_series "SPRD:S") Factors.Diff ]
        ~hierarchy:[ "F1" ]);
  fx_rejects "duplicate-ids" (fun () ->
      Factors.build_panel p
        [
          fx_spec "F1" (Factors.Diff_series "SPRD:S") Factors.Diff;
          fx_spec "F1" (Factors.Diff_series "VOL:V") Factors.Diff;
        ]
        ~hierarchy:[ "F1" ])

let test_fx_build_panel_order () =
  let p = fx_panel_obj () in
  let fp =
    Factors.build_panel p
      [
        fx_spec "F2"
          (Factors.Weighted
             { constituents = [ "IDX:A"; "IDX:B" ]; weights = [ 0.5; 0.5 ] })
          Factors.Simple;
        fx_spec "F1" (Factors.Diff_series "SPRD:S") Factors.Diff;
      ]
      ~hierarchy:[ "F1"; "F2" ]
  in
  Alcotest.check
    (Alcotest.array Alcotest.string)
    "order" [| "F1"; "F2" |] fp.ids;
  Alcotest.check Alcotest.int "n" 3 (Array.length fp.dates);
  Alcotest.check eps "f1c0" 0.002 fp.values.(0).(0);
  Alcotest.check eps "f2c0" 0.05 fp.values.(0).(1)

let test_fx_mvp_smoke () =
  let dir = "fixtures/stress-synthetic-v1" in
  if Sys.file_exists (Filename.concat dir "series_panel.csv") then (
    let panel = Stress_panel.load_dir dir in
    let fp =
      Factors.build_panel panel Factors.mvp_specs
        ~hierarchy:Factors.h1_hierarchy
    in
    Alcotest.check Alcotest.int "mvp-p" 22 (Factors.size fp);
    Alcotest.check Alcotest.string "first" "EQ_WORLD" fp.ids.(0);
    Alcotest.check Alcotest.bool "has-curv" true
      (Array.exists (String.equal "RATE_JPY_CURV") fp.ids);
    Alcotest.check Alcotest.bool "dates" true (Array.length fp.dates > 500);
    Alcotest.check Alcotest.bool "finite" true
      (let ok = ref true in
       Array.iter
         (fun r ->
           Array.iter (fun v -> if not (Float.is_finite v) then ok := false) r)
         fp.values;
       !ok);
    let j = Factors.factor_index fp "EQ_WORLD" in
    let mean =
      Array.fold_left (fun a r -> a +. r.(j)) 0. fp.values
      /. float_of_int (Array.length fp.values)
    in
    let var =
      Array.fold_left (fun a r -> a +. ((r.(j) -. mean) ** 2.)) 0. fp.values
      /. float_of_int (Array.length fp.values)
    in
    Alcotest.check Alcotest.bool "world-var" true (var > 0.))

(* --- orthogonalization + ridge stress model (P3) --- *)

let orth_example_matrix =
  [| [| 1.; 1. |]; [| 0.; 1. |]; [| -1.; 0. |]; [| 0.; -2. |] |]

let test_orth_goldens () =
  let o = Orthogonalize.orthogonalize [| "F1"; "F2" |] orth_example_matrix in
  Alcotest.check eps "mean0" 0. o.means.(0);
  Alcotest.check eps9 "v0" 1. o.v.(0);
  Alcotest.check eps9 "v1" (11. /. 12.) o.v.(1);
  Alcotest.check eps9 "r00" 1. o.r.(0).(0);
  Alcotest.check eps9 "r01" 0.5 o.r.(0).(1);
  Alcotest.check eps9 "r11" (sqrt (11. /. 12.)) o.r.(1).(1);
  Alcotest.check eps9 "r10" 0. o.r.(1).(0);
  (* reconstruction X = Z R (means are zero here) *)
  for i = 0 to 3 do
    for k = 0 to 1 do
      let s = ref 0. in
      for j = 0 to 1 do
        s := !s +. (o.z.(i).(j) *. o.r.(j).(k))
      done;
      Alcotest.check eps9 "recon" orth_example_matrix.(i).(k) !s
    done
  done;
  let dz = Orthogonalize.shock_to_z o [| 2.; 3. |] in
  Alcotest.check eps9 "dz0" 2. dz.(0);
  Alcotest.check eps9 "dz1" (2. /. sqrt (11. /. 12.)) dz.(1);
  let dx = Orthogonalize.z_to_shock o dz in
  Alcotest.check eps9 "dx0" 2. dx.(0);
  Alcotest.check eps9 "dx1" 3. dx.(1)

let test_orth_rejects () =
  let bad what mat =
    match
      try
        ignore (Orthogonalize.orthogonalize [| "F1"; "F2" |] mat);
        None
      with Orthogonalize.Orthogonalize_error _ -> Some ()
    with
    | Some () -> ()
    | None -> Alcotest.fail ("accepted degenerate matrix: " ^ what)
  in
  bad "collinear" [| [| 1.; 2. |]; [| 0.; 0. |]; [| -1.; -2. |]; [| 0.; 0. |] |];
  bad "constant" [| [| 1.; 5. |]; [| 0.; 5. |]; [| -1.; 5. |]; [| 0.; 5. |] |]

let orth_example_y o =
  Array.map (fun row -> (2. *. row.(0)) +. row.(1)) o.Orthogonalize.z

let test_ridge_goldens () =
  let o = Orthogonalize.orthogonalize [| "F1"; "F2" |] orth_example_matrix in
  let target =
    Stress_model.{ kind = Instrument; id = "T"; y = orth_example_y o }
  in
  let fit0 = Stress_model.ridge_fit o target ~lambda:0. in
  Alcotest.check eps9 "bz0" 2. fit0.beta_z.(0);
  Alcotest.check eps9 "bz1" 1. fit0.beta_z.(1);
  let b1 = sqrt (12. /. 11.) in
  Alcotest.check eps9 "bo1" b1 fit0.beta_orig.(1);
  Alcotest.check eps9 "bo0" (2. -. (0.5 *. b1)) fit0.beta_orig.(0);
  Alcotest.check eps9 "r2" 1. fit0.r2;
  Alcotest.check eps9 "attrib0" (16. /. 28.) fit0.attrib.(0);
  Alcotest.check eps9 "attrib1" (36. /. 84.) fit0.attrib.(1);
  (* s = mean(z_j'z_j) = (2+6)/2 = 4; lambda=0.5 -> denom +2 *)
  let fit5 = Stress_model.ridge_fit o target ~lambda:0.5 in
  Alcotest.check eps9 "shrunk0" 1. fit5.beta_z.(0);
  Alcotest.check eps9 "shrunk1" 0.75 fit5.beta_z.(1);
  (* dz=[1,0] -> dx = first row of R = [1, 0.5]; pnl = dz.beta_z = 1 *)
  Alcotest.check eps9 "predict" 1. (Stress_model.predict_pnl fit5 [| 1.; 0.5 |])

let test_cv_recovery () =
  let dates =
    Array.of_list
      (List.map Calendar.of_string
         [
           "2024-01-02";
           "2024-01-03";
           "2024-01-04";
           "2024-01-05";
           "2024-01-08";
           "2024-01-09";
           "2024-01-10";
           "2024-01-11";
         ])
  in
  let values =
    [|
      [| 1.; 0. |];
      [| -1.; 2. |];
      [| 2.; 1. |];
      [| -2.; -1. |];
      [| 1.; 3. |];
      [| -1.; 0. |];
      [| 2.; -2. |];
      [| -2.; 1. |];
    |]
  in
  let fp = Factors.{ ids = [| "F1"; "F2" |]; dates; values } in
  let y = Array.map (fun r -> (1.5 *. r.(0)) -. (0.5 *. r.(1))) values in
  let target = Stress_model.{ kind = Stress_model.Instrument; id = "T"; y } in
  let model =
    Stress_model.fit_model fp [ target ] ~grid:[ 0.; 0.01; 0.1; 1. ]
      ~min_train:5 ~n_folds:2
  in
  Alcotest.check eps "lambda0" 0. model.lambda;
  let fit = List.hd model.fits in
  Alcotest.check eps9 "beta0" 1.5 fit.beta_orig.(0);
  Alcotest.check eps9 "beta1" (-0.5) fit.beta_orig.(1);
  let diag = Stress_model.diagnostics model in
  Alcotest.check Alcotest.int "diag-n" 2 (List.length diag);
  Alcotest.check Alcotest.bool "first-clean" false
    (List.hd diag).Stress_model.mostly_explained

let test_stress_model_mvp_smoke () =
  let dir = "fixtures/stress-synthetic-v1" in
  if Sys.file_exists (Filename.concat dir "series_panel.csv") then (
    let panel = Stress_panel.load_dir dir in
    let fp =
      Factors.build_panel panel Factors.mvp_specs
        ~hierarchy:Factors.h1_hierarchy
    in
    let j_world = Factors.factor_index fp "EQ_WORLD" in
    let j_level = Factors.factor_index fp "RATE_USD_LEVEL" in
    let y_port = Array.map (fun r -> 1000. *. r.(j_world)) fp.values in
    let y_inst =
      Array.map (fun r -> (2. *. r.(j_level)) +. (0.5 *. r.(j_world))) fp.values
    in
    let targets =
      [
        Stress_model.{ kind = Portfolio; id = "PORT"; y = y_port };
        Stress_model.{ kind = Instrument; id = "INST"; y = y_inst };
      ]
    in
    let model =
      Stress_model.fit_model fp targets ~grid:[ 0.; 0.03; 0.3; 3. ]
        ~min_train:400 ~n_folds:3
    in
    Alcotest.check Alcotest.bool "lambda-in-grid" true
      (List.mem model.lambda [ 0.; 0.03; 0.3; 3. ]);
    Alcotest.check Alcotest.int "n-fits" 2 (List.length model.fits);
    let fit = List.hd model.fits in
    Alcotest.check Alcotest.bool "port-beta-finite" true
      (Array.for_all Float.is_finite fit.beta_orig);
    if model.lambda = 0. then
      Alcotest.check eps "port-world-beta" 1000. fit.beta_orig.(j_world);
    let diag = Stress_model.diagnostics model in
    Alcotest.check Alcotest.int "diag-22" 22 (List.length diag);
    Alcotest.check eps9 "v-world" 1. (List.hd diag).Stress_model.v_j)

(* --- macro stress scenarios + spread_shift pricing (P4/P5) --- *)

let st_scenario id kind shocks window =
  Stress.{ id; label = id; kind; horizon_days = 1; shocks; window }

let st_shock fid v = Stress.{ factor_id = fid; value = v; unit = "decimal" }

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

let test_st_complete () =
  let o = Orthogonalize.orthogonalize [| "F1"; "F2" |] orth_example_matrix in
  let fp =
    Factors.
      {
        ids = [| "F1"; "F2" |];
        dates =
          Array.of_list
            (List.map Calendar.of_string
               [ "2024-01-02"; "2024-01-03"; "2024-01-04"; "2024-01-05" ]);
        values = orth_example_matrix;
      }
  in
  let gen =
    Stress.generate o fp
      (st_scenario "S1" Stress.Hypothetical [ st_shock "F1" (-0.2) ] None)
  in
  Alcotest.check eps9 "dz0" (-0.2) gen.dz.(0);
  Alcotest.check eps9 "dz1" 0. gen.dz.(1);
  Alcotest.check eps9 "dx0" (-0.2) gen.dx.(0);
  Alcotest.check eps9 "dx1-cond" (-0.1) gen.dx.(1);
  let gen2 =
    Stress.generate o fp
      (st_scenario "S2" Stress.Hypothetical
         [ st_shock "F1" (-0.2); st_shock "F2" 0.05 ]
         None)
  in
  Alcotest.check eps9 "dx0-repro" (-0.2) gen2.dx.(0);
  Alcotest.check eps9 "dx1-repro" 0.05 gen2.dx.(1);
  Alcotest.check eps9 "dz1-both" (0.15 /. sqrt (11. /. 12.)) gen2.dz.(1);
  (match
     try
       ignore
         (Stress.generate o fp
            (st_scenario "BAD" Stress.Hypothetical [ st_shock "ZZ" 1. ] None));
       None
     with Stress.Stress_error _ -> Some ()
   with
  | Some () -> ()
  | None -> Alcotest.fail "accepted unknown factor shock");
  let hist =
    Stress.generate o fp
      (st_scenario "H1" Stress.Historical []
         (Some (Calendar.of_string "2024-01-03", Calendar.of_string "2024-01-04")))
  in
  Alcotest.check eps "hist0" (-1.) hist.dx.(0);
  Alcotest.check eps "hist1" 1. hist.dx.(1);
  ignore
    (Stress.scenario_to_yojson (st_scenario "S1" Stress.Hypothetical [] None));
  (match
     try
       ignore
         (Stress.generate o
            { fp with Factors.ids = [| "F2"; "F1" |] }
            (st_scenario "BAD" Stress.Hypothetical [] None));
       None
     with Stress.Stress_error _ -> Some ()
   with
  | Some () -> ()
  | None -> Alcotest.fail "accepted hierarchy id/order mismatch");
  match
    try
      ignore
        (Stress_model.predict_pnl
           (st_fit Stress_model.Portfolio "P" [| 1.; 2. |])
           [| 1. |]);
      None
    with Stress_model.Stress_model_error _ -> Some ()
  with
  | Some () -> ()
  | None -> Alcotest.fail "accepted shock width mismatch"

let test_st_translate () =
  let o = Orthogonalize.orthogonalize [| "F1"; "F2" |] orth_example_matrix in
  let model : Stress_model.model =
    {
      orth = o;
      lambda = 0.;
      fits =
        [
          st_fit Stress_model.Instrument "A" [| 1.; 2. |];
          st_fit Stress_model.Fx "USD" [| 0.; 1. |];
          st_fit Stress_model.Curve_tenor "SWAP:EUR:2Y" [| 1.; 0. |];
          st_fit Stress_model.Credit_curve "RATING:BBB:EUR" [| 0.; 3. |];
          st_fit Stress_model.Curve_tenor "RATING:BBB:EUR:5Y" [| 1.; 0. |];
          st_fit Stress_model.Portfolio "PORT" [| 1.; 1. |];
        ];
    }
  in
  let tr = Stress.translate model [| 0.1; -0.2 |] in
  Alcotest.check Alcotest.bool "no-rating-ir" false
    (List.exists
       (fun (n, _) ->
         String.length n >= 14 && String.sub n 0 14 = "IR:RATING:BBB:")
       tr.engine_shocks);
  Alcotest.check eps "eq-a" (-0.3) (List.assoc "EQ:A" tr.engine_shocks);
  Alcotest.check eps "fx-usd" (-0.2) (List.assoc "FX:USD" tr.engine_shocks);
  Alcotest.check eps "ir-swap" 0.1
    (List.assoc "IR:SWAP:EUR:2Y" tr.engine_shocks);
  Alcotest.check eps "spread-sum" (-0.5)
    (List.assoc "RATING:BBB:EUR" tr.spread_shift);
  Alcotest.check eps "port-beta" (-0.1) (List.assoc "PORT" tr.beta_pnl);
  Alcotest.check eps "no-vix" 0. tr.vol_points;
  let vec =
    Stress.to_engine_vector tr [| "EQ:A"; "FX:USD"; "IR:SWAP:EUR:2Y" |]
  in
  Alcotest.check eps "vec0" (-0.3) vec.(0);
  Alcotest.check eps "vec2" 0.1 vec.(2);
  match
    try
      ignore
        (Stress.to_engine_vector
           { tr with engine_shocks = [ ("EQ:ZZ", 1.) ] }
           [| "EQ:A" |]);
      None
    with Stress.Stress_error _ -> Some ()
  with
  | Some () -> ()
  | None -> Alcotest.fail "accepted unknown engine shock"

let test_st_spread_shift_pricing () =
  let d1 = Calendar.of_string "2024-08-21" in
  let d2 = Calendar.of_string "2024-08-22" in
  let grid cid base =
    List.concat_map
      (fun date ->
        List.map
          (fun (tenor, yrs) ->
            {
              Marketdata.date;
              curve_id = cid;
              tenor;
              tenor_years = yrs;
              zero_rate = base +. (0.0005 *. yrs);
            })
          Marketdata.tenors)
      [ d1; d2 ]
  in
  let bundle : Marketdata.bundle =
    {
      prices =
        List.map
          (fun date ->
            {
              Marketdata.date;
              instrument_id = "DUMMY";
              close = Money.decimal_of_string "100.00";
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
                rate_to_eur = Money.decimal_of_string "1.0";
              };
              {
                Marketdata.date;
                currency = "USD";
                rate_to_eur = Money.decimal_of_string "0.9";
              };
            ])
          [ d1; d2 ];
      curves = grid "SWAP:USD" 0.035 @ grid "ISSUER:US energy co 0:USD" 0.05;
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  let state = Market.market_state bundle d2 in
  let inst = bond_inst "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let book =
    Pricing.build_book [ holding "C1" "5" ] [ ("C1", inst) ] state "EUR" None
  in
  let factors =
    Market.build_factors bundle ~equity_ids:[] ~fx_ccys:[ "USD" ]
      ~curve_ccys:[ "ISSUER:US energy co 0:USD"; "SWAP:USD" ]
      ~history_days:(Some 1)
  in
  let pricer = Pricing.make_pricer book state factors in
  let zero = Array.make (Market.size factors) 0. in
  let v0 = (Pricing.values pricer [| zero |] ()).(0).(0) in
  let v1 =
    (Pricing.values pricer [| zero |]
       ~spread_shift:[ ("ISSUER:US energy co 0:USD", 0.015) ]
       ()).(0).(0)
  in
  let v_other =
    (Pricing.values pricer [| zero |] ~spread_shift:[ ("SWAP:USD", 0.015) ] ()).(
    0).(0)
  in
  Alcotest.check Alcotest.bool "widens-falls" true (v1 < v0);
  Alcotest.check eps9 "other-curve-immune" v0 v_other;
  let e = Pricing.exposures pricer in
  let expected_drop = e.dv01.(0) *. 150. in
  Alcotest.check Alcotest.bool "dv01-magnitude" true
    (abs_float (v0 -. v1 -. expected_drop) < 0.25 *. expected_drop)

let test_st_macro_rows () =
  (* Tiny 2-day bond book (same shape as the spread_shift pricing test). *)
  let d1 = Calendar.of_string "2024-08-21" in
  let d2 = Calendar.of_string "2024-08-22" in
  let grid cid base =
    List.concat_map
      (fun date ->
        List.map
          (fun (tenor, yrs) ->
            {
              Marketdata.date;
              curve_id = cid;
              tenor;
              tenor_years = yrs;
              zero_rate = base +. (0.0005 *. yrs);
            })
          Marketdata.tenors)
      [ d1; d2 ]
  in
  let bundle : Marketdata.bundle =
    {
      prices =
        List.map
          (fun date ->
            {
              Marketdata.date;
              instrument_id = "DUMMY";
              close = Money.decimal_of_string "100.00";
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
                rate_to_eur = Money.decimal_of_string "1.0";
              };
              {
                Marketdata.date;
                currency = "USD";
                rate_to_eur = Money.decimal_of_string "0.9";
              };
            ])
          [ d1; d2 ];
      curves = grid "SWAP:USD" 0.035 @ grid "ISSUER:US energy co 0:USD" 0.05;
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  let state = Market.market_state bundle d2 in
  let inst = bond_inst "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let book =
    Pricing.build_book [ holding "C1" "5" ] [ ("C1", inst) ] state "EUR" None
  in
  let factors =
    Market.build_factors bundle ~equity_ids:[] ~fx_ccys:[ "USD" ]
      ~curve_ccys:[ "ISSUER:US energy co 0:USD"; "SWAP:USD" ]
      ~history_days:(Some 1)
  in
  let pricer = Pricing.make_pricer book state factors in
  let fp =
    Factors.
      {
        ids = [| "EQ_WORLD"; "CRED_IG" |];
        dates =
          Array.of_list
            (List.map Calendar.of_string
               [ "2024-01-02"; "2024-01-03"; "2024-01-04"; "2024-01-05" ]);
        values = orth_example_matrix;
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
  let scenarios =
    [
      st_scenario "CRED_UP" Stress.Hypothetical
        [ st_shock "CRED_IG" 0.015 ]
        None;
    ]
  in
  let v0 = Pricing.base_values pricer in
  let nav = Array.fold_left ( +. ) 0. v0 in
  let rows = Run.macro_stress_rows pricer book v0 nav factors macro scenarios in
  let pnl_row =
    List.find
      (fun (r : Run.result_row) -> r.measure = "pnl" && r.key = Some "CRED_UP")
      rows
  in
  let zero = Array.make (Market.size factors) 0. in
  let expected =
    Array.fold_left ( +. ) 0.
      (Pricing.values pricer [| zero |] ~horizon_days:1
         ~spread_shift:[ ("ISSUER:US energy co 0:USD", 0.015) ]
         ()).(0)
    -. nav
  in
  Alcotest.check eps9 "macro-pnl" expected pnl_row.value;
  Alcotest.check Alcotest.bool "macro-negative" true (pnl_row.value < 0.)

(* --- P6: config macro scenarios, auto targets, PG extraction --- *)

let test_config_macro_roundtrip () =
  let sc =
    st_scenario "M1" Stress.Hypothetical [ st_shock "EQ_WORLD" (-0.2) ] None
  in
  let cfg = { Config.default with stress_macro = [ sc ] } in
  let back = Config.of_yojson (Config.to_yojson cfg) in
  Alcotest.check Alcotest.int "n" 1 (List.length back.stress_macro);
  Alcotest.check Alcotest.string "id" "M1" (List.hd back.stress_macro).id;
  Alcotest.check eps "val" (-0.2)
    (List.hd (List.hd back.stress_macro).shocks).value;
  match Config.to_yojson cfg with
  | `Assoc l ->
      let legacy =
        Config.of_yojson (`Assoc (List.remove_assoc "stress_macro" l))
      in
      Alcotest.check Alcotest.int "legacy-default" 0
        (List.length legacy.stress_macro)
  | _ -> Alcotest.fail "config json not assoc"

let test_macro_fit_targets () =
  let start = Calendar.of_string "2024-01-02" in
  let dates = Array.init 40 (fun i -> Calendar.add_business_days start i) in
  let money x = Money.decimal_of_string (Printf.sprintf "%.8f" x) in
  let curve_rows cid base spread_slope =
    Array.to_list dates
    |> List.mapi (fun i date ->
        List.map
          (fun (tenor, yrs) ->
            {
              Marketdata.date;
              curve_id = cid;
              tenor;
              tenor_years = yrs;
              zero_rate =
                base +. (0.001 *. yrs)
                +. ((0.00005 +. spread_slope) *. float_of_int i);
            })
          Marketdata.tenors)
    |> List.concat
  in
  let bundle : Marketdata.bundle =
    {
      prices =
        List.filter_map
          (fun (i, date) ->
            if i = 0 then None
            else
              Some
                {
                  Marketdata.date;
                  instrument_id = "E1";
                  close = money (100. *. exp (0.001 *. float_of_int i));
                  currency = "USD";
                })
          (List.mapi (fun i d -> (i, d)) (Array.to_list dates));
      fx =
        List.concat_map
          (fun date ->
            [
              { Marketdata.date; currency = "EUR"; rate_to_eur = money 1. };
              {
                Marketdata.date;
                currency = "USD";
                rate_to_eur = money (0.9 *. exp (0.0005 *. 1.));
              };
            ])
          (Array.to_list dates);
      curves =
        curve_rows "SWAP:USD" 0.03 0.
        @ curve_rows "ISSUER:US energy co 0:USD" 0.03 0.0002
        @ curve_rows "GOV:DE:EUR" 0.025 0.;
      vols = [];
      spreads = [];
      dividends = [];
    }
  in
  (* fx above is constant by construction except the placeholder factor;
     rebuild fx with the intended per-day drift: *)
  let bundle =
    {
      bundle with
      fx =
        List.mapi
          (fun i date ->
            [
              { Marketdata.date; currency = "EUR"; rate_to_eur = money 1. };
              {
                Marketdata.date;
                currency = "USD";
                rate_to_eur = money (0.9 *. exp (0.0005 *. float_of_int i));
              };
            ])
          (Array.to_list dates)
        |> List.concat;
    }
  in
  let eq_inst : Refdata.instrument_record =
    {
      instrument_id = "E1";
      inst_type = Refdata.Equity;
      currency = "USD";
      terms = [];
      overlay = false;
      base_instrument_id = None;
    }
  in
  let bond = bond_inst "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let gov = bond_inst "GOV1" Refdata.Gov_bond "EUR" (gov_terms ()) in
  let as_of = dates.(Array.length dates - 1) in
  let state = Market.market_state bundle as_of in
  let book =
    Pricing.build_book
      [ holding "E1" "10"; holding "C1" "5"; holding "GOV1" "3" ]
      [ ("E1", eq_inst); ("C1", bond); ("GOV1", gov) ]
      state "EUR" None
  in
  let fp =
    Factors.
      {
        ids = [| "F1" |];
        dates;
        values = Array.make_matrix (Array.length dates) 1 0.;
      }
  in
  let fp', targets = Macro_fit.build_targets bundle book fp in
  Alcotest.check Alcotest.int "common" 38 (Array.length fp'.dates);
  let has kind id =
    List.exists
      (fun (t : Stress_model.target) -> t.kind = kind && t.id = id)
      targets
  in
  Alcotest.check Alcotest.bool "inst" true (has Stress_model.Instrument "E1");
  Alcotest.check Alcotest.bool "fx" true (has Stress_model.Fx "USD");
  Alcotest.check Alcotest.bool "tenor" true
    (has Stress_model.Curve_tenor "GOV:DE:EUR:2Y");
  Alcotest.check Alcotest.bool "credit" true
    (has Stress_model.Credit_curve "ISSUER:US energy co 0:USD");
  let credit =
    List.find
      (fun (t : Stress_model.target) -> t.kind = Stress_model.Credit_curve)
      targets
  in
  Alcotest.check Alcotest.int "credit-len" 38 (Array.length credit.y);
  Alcotest.check eps "credit-slope" 0.0002 credit.y.(0)

let test_pg_stress_extract () =
  let payload =
    `Assoc
      [
        ( "diagnostics",
          `Assoc [ ("stress_model", `Assoc [ ("lambda", `Float 0.1) ]) ] );
      ]
  in
  (match Risk_api.Pg.stress_model_of_payload payload with
  | Some _ -> ()
  | None -> Alcotest.fail "stress_model not extracted");
  match
    Risk_api.Pg.stress_model_of_payload (`Assoc [ ("diagnostics", `Assoc []) ])
  with
  | None -> ()
  | Some _ -> Alcotest.fail "phantom stress_model"

let test_macro_fit_mini_smoke () =
  let dir = "fixtures/mini-v1" in
  let panel_dir = "fixtures/stress-synthetic-v1" in
  if
    Sys.file_exists (Filename.concat dir "marketdata.json")
    && Sys.file_exists (Filename.concat panel_dir "series_panel.csv")
  then (
    let open Yojson.Basic.Util in
    let manifest =
      Yojson.Basic.from_file (Filename.concat dir "manifest.json")
    in
    let as_of = manifest |> member "as_of" |> to_string |> Calendar.of_string in
    let holdings =
      Holdings.holdings_of_file (Filename.concat dir "holdings.json")
    in
    let instruments =
      Refdata.instruments_of_file (Filename.concat dir "instruments.json")
    in
    let bundle =
      Marketdata.bundle_of_file (Filename.concat dir "marketdata.json")
    in
    let state = Market.market_state bundle as_of in
    let book = Pricing.build_book holdings instruments state "EUR" None in
    let panel = Stress_panel.load_dir panel_dir in
    let fit =
      Macro_fit.fit_from_panel panel bundle book ~base_currency:"EUR"
        ~grid:Macro_fit.default_grid ~min_train:250 ~n_folds:3
    in
    Alcotest.check Alcotest.bool "fits" true (fit.model.fits <> []);
    Alcotest.check Alcotest.bool "lambda-in-grid" true
      (List.mem fit.model.lambda Macro_fit.default_grid);
    Alcotest.check Alcotest.bool "aligned" true
      (Array.length fit.factor_panel.dates >= 50))

(* --- stress validation (P7) --- *)

let test_val_benchmarks () =
  let panel = fx_panel_obj () in
  let spec_w =
    fx_spec "EQ_US"
      (Factors.Weighted { constituents = [ "IDX:A" ]; weights = [ 1. ] })
      Factors.Simple
  in
  let fp = Factors.build_panel panel [ spec_w ] ~hierarchy:[ "EQ_US" ] in
  let rows = Stress_validation.factor_benchmarks panel [ spec_w ] fp in
  Alcotest.check Alcotest.int "bench-n" 1 (List.length rows);
  let r = List.hd rows in
  Alcotest.check Alcotest.string "bench-id" "IDX:A" r.benchmark_id;
  Alcotest.check eps9 "corr1" 1. r.correlation;
  Alcotest.check eps9 "rms0" 0. r.rms_deviation;
  let spec_pc =
    fx_spec "RATE_X_LEVEL"
      (Factors.Curve_pc
         { series_ids = [ "YLD:X:S"; "YLD:X:L" ]; pc_index = 0 })
      Factors.Diff
  in
  let fp2 =
    Factors.build_panel panel [ spec_pc ] ~hierarchy:[ "RATE_X_LEVEL" ]
  in
  let rows2 = Stress_validation.factor_benchmarks panel [ spec_pc ] fp2 in
  Alcotest.check eps9 "pc-corr1" 1. (List.hd rows2).correlation

let test_val_window_backtest () =
  let dates =
    Array.init 24 (fun i ->
        Calendar.add_business_days (Calendar.of_string "2024-01-02") i)
  in
  let values =
    Array.init 24 (fun i ->
        let f1 = float_of_int ((i * 7) mod 5 - 2) *. 0.01 in
        let f2 = float_of_int ((i * 3) mod 7 - 3) *. 0.005 in
        [| f1; f2 |])
  in
  let fp = Factors.{ ids = [| "F1"; "F2" |]; dates; values } in
  let y = Array.map (fun r -> (1.5 *. r.(0)) -. (0.5 *. r.(1))) values in
  let target =
    Stress_model.{ kind = Stress_model.Instrument; id = "T"; y }
  in
  let bt =
    Stress_validation.window_backtest fp [ target ] ~lambda:0.
      ~window_days:5 ~step_days:5 ~min_train:10
  in
  Alcotest.check Alcotest.int "windows" 2 bt.n_windows;
  let e = List.hd bt.errors in
  Alcotest.check Alcotest.bool "exact" true (e.mae < 1e-9 && e.rmse < 1e-9)

let test_val_churn () =
  let o = Orthogonalize.orthogonalize [| "F1"; "F2" |] orth_example_matrix in
  let mkfit beta se =
    Stress_model.
      {
        target_kind = Instrument;
        target_id = "T";
        beta_z = beta;
        beta_orig = beta;
        se_orig = se;
        attrib = [| 0.; 0. |];
        mean_y = 0.;
        sigma = 0.;
        r2 = 0.;
      }
  in
  let ma : Stress_model.model =
    { orth = o; lambda = 0.; fits = [ mkfit [| 1.; 2. |] [| 0.5; 0.0 |] ] }
  in
  let mb : Stress_model.model =
    { orth = o; lambda = 0.; fits = [ mkfit [| 1.3; 2. |] [| 0.5; 0.0 |] ] }
  in
  let rows = Stress_validation.beta_churn ma mb in
  Alcotest.check Alcotest.int "churn-n" 2 (List.length rows);
  let r0 = List.hd rows in
  Alcotest.check eps "delta" 0.3 r0.delta;
  Alcotest.check eps "ratio" 0.6 r0.se_ratio;
  Alcotest.check eps "ratio-zero-se" 0. (List.nth rows 1).se_ratio

let val_rejects what f =
  match
    try
      ignore (f ());
      None
    with
    | Stress_validation.Validation_error _ -> Some ()
    | Not_found -> Alcotest.fail (what ^ ": raised Not_found")
  with
  | Some () -> ()
  | None -> Alcotest.fail ("accepted bad validation input: " ^ what)

let test_val_window_backtest_kind_id () =
  let dates =
    Array.init 24 (fun i ->
        Calendar.add_business_days (Calendar.of_string "2024-01-02") i)
  in
  let values =
    Array.init 24 (fun i ->
        let f1 = float_of_int ((i * 7) mod 5 - 2) *. 0.01 in
        let f2 = float_of_int ((i * 3) mod 7 - 3) *. 0.005 in
        [| f1; f2 |])
  in
  let fp = Factors.{ ids = [| "F1"; "F2" |]; dates; values } in
  let y_inst = Array.map (fun r -> (1.5 *. r.(0)) -. (0.5 *. r.(1))) values in
  let y_fx = Array.map (fun r -> (3.0 *. r.(0)) +. 0.01) values in
  let targets =
    [
      Stress_model.{ kind = Stress_model.Instrument; id = "T"; y = y_inst };
      Stress_model.{ kind = Stress_model.Fx; id = "T"; y = y_fx };
    ]
  in
  let bt =
    Stress_validation.window_backtest fp targets ~lambda:0. ~window_days:5
      ~step_days:5 ~min_train:10
  in
  Alcotest.check Alcotest.int "windows" 2 bt.n_windows;
  Alcotest.check Alcotest.int "two-kinds" 2 (List.length bt.errors);
  let find kind =
    match
      List.find_opt
        (fun (e : Stress_validation.target_error) ->
          e.kind = kind && String.equal e.target_id "T")
        bt.errors
    with
    | Some e -> e
    | None -> Alcotest.fail "missing target kind for shared id T"
  in
  let inst = find Stress_model.Instrument in
  let fx = find Stress_model.Fx in
  Alcotest.check Alcotest.int "inst-n" 2 inst.n_windows;
  Alcotest.check Alcotest.int "fx-n" 2 fx.n_windows;
  Alcotest.check Alcotest.bool "inst-exact" true (inst.mae < 1e-9);
  Alcotest.check Alcotest.bool "fx-separate" true (fx.mae > 1e-6)

let test_val_benchmark_missing_date () =
  let panel_csv =
    "date,series_id,value,currency,unit\n\
     2024-01-02,IDX:A,100,USD,index_level\n\
     2024-01-02,IDX:B,50,EUR,index_level\n\
     2024-01-03,IDX:B,51,EUR,index_level\n\
     2024-01-04,IDX:A,121,USD,index_level\n\
     2024-01-04,IDX:B,55,EUR,index_level\n\
     2024-01-05,IDX:A,133.1,USD,index_level\n\
     2024-01-05,IDX:B,60.5,EUR,index_level\n"
  in
  let panel =
    Stress_panel.of_csv_strings ~panel_csv ~meta_csv:fx_meta
      ~manifest_json:sp_manifest
  in
  let spec =
    {
      (fx_spec "EQ_US"
         (Factors.Weighted
            { constituents = [ "IDX:A"; "IDX:B" ]; weights = [ 0.5; 0.5 ] })
         Factors.Simple)
      with
      calendar = Stress_panel.Union_ffill;
    }
  in
  let fp = Factors.build_panel panel [ spec ] ~hierarchy:[ "EQ_US" ] in
  val_rejects "missing-benchmark-date" (fun () ->
      Stress_validation.factor_benchmarks panel [ spec ] fp)

let test_val_pearson_zero_variance () =
  val_rejects "zero-variance" (fun () ->
      Stress_validation.pearson [| 1.; 1.; 1. |] [| 0.; 1.; 2. |])

let test_val_nonpositive_level () =
  let panel_ok = fx_panel_obj () in
  let spec_simple =
    fx_spec "EQ_US"
      (Factors.Weighted { constituents = [ "IDX:A" ]; weights = [ 1. ] })
      Factors.Simple
  in
  let spec_log =
    fx_spec "EQ_US"
      (Factors.Weighted { constituents = [ "IDX:A" ]; weights = [ 1. ] })
      Factors.Log_return
  in
  let fp_simple =
    Factors.build_panel panel_ok [ spec_simple ] ~hierarchy:[ "EQ_US" ]
  in
  let fp_log =
    Factors.build_panel panel_ok [ spec_log ] ~hierarchy:[ "EQ_US" ]
  in
  let bad_csv level =
    "date,series_id,value,currency,unit\n"
    ^ "2024-01-02,IDX:A,100,USD,index_level\n"
    ^ Printf.sprintf "2024-01-03,IDX:A,%s,USD,index_level\n" level
    ^ "2024-01-04,IDX:A,121,USD,index_level\n"
    ^ "2024-01-05,IDX:A,133.1,USD,index_level\n"
  in
  let panel_zero =
    Stress_panel.of_csv_strings ~panel_csv:(bad_csv "0") ~meta_csv:fx_meta
      ~manifest_json:sp_manifest
  in
  let panel_neg =
    Stress_panel.of_csv_strings ~panel_csv:(bad_csv "-1") ~meta_csv:fx_meta
      ~manifest_json:sp_manifest
  in
  val_rejects "simple-zero" (fun () ->
      Stress_validation.factor_benchmarks panel_zero [ spec_simple ] fp_simple);
  val_rejects "simple-neg" (fun () ->
      Stress_validation.factor_benchmarks panel_neg [ spec_simple ] fp_simple);
  val_rejects "log-zero" (fun () ->
      Stress_validation.factor_benchmarks panel_zero [ spec_log ] fp_log);
  val_rejects "log-neg" (fun () ->
      Stress_validation.factor_benchmarks panel_neg [ spec_log ] fp_log)

let test_val_smoke () =
  let dir = "fixtures/mini-v1" in
  let panel_dir = "fixtures/stress-synthetic-v1" in
  if
    Sys.file_exists (Filename.concat dir "marketdata.json")
    && Sys.file_exists (Filename.concat panel_dir "series_panel.csv")
  then (
    let open Yojson.Basic.Util in
    let manifest =
      Yojson.Basic.from_file (Filename.concat dir "manifest.json")
    in
    let as_of =
      manifest |> member "as_of" |> to_string |> Calendar.of_string
    in
    let holdings =
      Holdings.holdings_of_file (Filename.concat dir "holdings.json")
    in
    let instruments =
      Refdata.instruments_of_file (Filename.concat dir "instruments.json")
    in
    let bundle =
      Marketdata.bundle_of_file (Filename.concat dir "marketdata.json")
    in
    let state = Market.market_state bundle as_of in
    let book = Pricing.build_book holdings instruments state "EUR" None in
    let panel = Stress_panel.load_dir panel_dir in
    let fit =
      Macro_fit.fit_from_panel panel bundle book ~base_currency:"EUR"
        ~grid:[ 0.; 0.1; 1. ] ~min_train:250 ~n_folds:3
    in
    let bench =
      Stress_validation.factor_benchmarks panel fit.specs fit.factor_panel
    in
    Alcotest.check Alcotest.bool "bench-finite" true
      (List.for_all
         (fun (r : Stress_validation.benchmark_row) ->
           Float.is_finite r.correlation && Float.is_finite r.rms_deviation)
         bench);
    let t = Array.length fit.factor_panel.dates in
    let p = Factors.size fit.factor_panel in
    let bt =
      Stress_validation.window_backtest fit.factor_panel fit.targets
        ~lambda:fit.model.lambda ~window_days:20 ~step_days:20
        ~min_train:(max (p + 2) (t / 2))
    in
    Alcotest.check Alcotest.bool "bt-windows" true (bt.n_windows >= 1);
    Alcotest.check Alcotest.bool "bt-finite" true
      (List.for_all
         (fun (e : Stress_validation.target_error) -> Float.is_finite e.rmse)
         bt.errors))

let () =
  Alcotest.run "risk-ai"
    [
      ( "money",
        [
          Alcotest.test_case "parse" `Quick test_money_parse;
          Alcotest.test_case "rejects" `Quick test_money_rejects;
          Alcotest.test_case "quantize" `Quick test_money_quantize;
          Alcotest.test_case "exact" `Quick test_money_exact;
        ] );
      ( "taxonomy",
        [
          Alcotest.test_case "roundtrip" `Quick test_taxonomy_roundtrip;
          Alcotest.test_case "rejects" `Quick test_taxonomy_rejects;
        ] );
      ( "calendar",
        [
          Alcotest.test_case "easter" `Quick test_easter;
          Alcotest.test_case "target2" `Quick test_target2;
          Alcotest.test_case "arith" `Quick test_biz_arith;
        ] );
      ("currencies", [ Alcotest.test_case "iso" `Quick test_currencies ]);
      ( "stats",
        [
          Alcotest.test_case "ewma" `Quick test_ewma;
          Alcotest.test_case "sample-cov" `Quick test_sample_cov;
          Alcotest.test_case "psd" `Quick test_psd;
          Alcotest.test_case "var-es" `Quick test_var_es;
          Alcotest.test_case "components" `Quick test_components;
          Alcotest.test_case "mc-shape" `Quick test_mc_shape;
        ] );
      ( "options",
        [
          Alcotest.test_case "ndtr" `Quick test_ndtr;
          Alcotest.test_case "parity" `Quick test_put_call_parity;
          Alcotest.test_case "american" `Quick test_american_bounds;
          Alcotest.test_case "amer-shootout" `Slow test_amer_accuracy;
        ] );
      ( "config",
        [
          Alcotest.test_case "defaults" `Quick test_config_defaults;
          Alcotest.test_case "roundtrip" `Quick test_config_roundtrip;
          Alcotest.test_case "vol-compat" `Quick test_config_vol_compat;
        ] );
      ("fixtures", [ Alcotest.test_case "load" `Quick test_fixtures ]);
      ( "db",
        [
          Alcotest.test_case "contract-ok" `Quick test_db_contract_ok;
          Alcotest.test_case "grid-reject" `Quick test_db_contract_grid_reject;
        ] );
      ( "bonds",
        [
          Alcotest.test_case "gov-curve" `Quick test_bond_gov_curve;
          Alcotest.test_case "issuer-preferred" `Quick
            test_bond_issuer_preferred;
          Alcotest.test_case "rating-fallback" `Quick test_bond_rating_fallback;
          Alcotest.test_case "no-curve-fails" `Quick test_bond_no_curve_fails;
          Alcotest.test_case "gov-not-swap" `Quick
            test_bond_gov_uses_gov_not_swap;
          Alcotest.test_case "ytm-par" `Quick test_bond_ytm_par;
          Alcotest.test_case "ytm-zero" `Quick test_bond_ytm_zero;
          Alcotest.test_case "ytm-fixtures" `Quick test_bond_ytm_fixtures;
        ] );
      ("pricing", [ Alcotest.test_case "ws-reuse" `Quick test_ws_reuse ]);
      ( "api",
        [
          Alcotest.test_case "roundtrip" `Quick test_api_roundtrip;
          Alcotest.test_case "cancel" `Quick test_api_cancel;
          Alcotest.test_case "routes" `Quick test_api_routes;
        ] );
      ( "csv",
        [
          Alcotest.test_case "basic" `Quick test_csv_basic;
          Alcotest.test_case "quoted" `Quick test_csv_quoted;
          Alcotest.test_case "crlf" `Quick test_csv_crlf_no_trailing;
          Alcotest.test_case "rejects" `Quick test_csv_rejects;
          Alcotest.test_case "col" `Quick test_csv_col;
        ] );
      ( "ssvi",
        [
          Alcotest.test_case "atm-identity" `Quick test_ssvi_atm;
          Alcotest.test_case "bounds" `Quick test_ssvi_bounds;
          Alcotest.test_case "roundtrip" `Quick test_ssvi_roundtrip;
        ] );
      ( "optim",
        [
          Alcotest.test_case "rosenbrock" `Quick test_optim_rosenbrock;
          Alcotest.test_case "ssvi-vs-scipy" `Quick test_optim_ssvi_scipy;
        ] );
      ( "quotes",
        [
          Alcotest.test_case "roundtrip" `Quick test_quotes_roundtrip;
          Alcotest.test_case "amer" `Quick test_quotes_amer;
          Alcotest.test_case "grid-itm" `Quick test_quotes_grid_itm;
          Alcotest.test_case "grid" `Quick test_quotes_grid;
        ] );
      ( "calibration",
        [
          Alcotest.test_case "recovery" `Quick test_cal_recovery;
          Alcotest.test_case "history" `Quick test_cal_history;
          Alcotest.test_case "json" `Quick test_cal_json;
          Alcotest.test_case "recanon" `Quick test_cal_recanon;
          Alcotest.test_case "failure" `Quick test_cal_failure;
        ] );
      ( "pca-latent",
        [
          Alcotest.test_case "gaps" `Quick test_plat_gaps;
          Alcotest.test_case "pca" `Quick test_plat_pca;
          Alcotest.test_case "base" `Quick test_plat_base;
        ] );
      ("vol-e2e", [ Alcotest.test_case "bootstrap" `Quick test_e2e_bootstrap ]);
      ( "surface-constraints",
        [
          Alcotest.test_case "valid" `Quick test_sc_valid;
          Alcotest.test_case "structural" `Quick test_sc_structural;
          Alcotest.test_case "calendar" `Quick test_sc_calendar;
          Alcotest.test_case "shape" `Quick test_sc_shape;
          Alcotest.test_case "gj" `Quick test_sc_gj;
        ] );
      ( "stress-panel",
        [
          Alcotest.test_case "load-align" `Quick test_sp_load_align;
          Alcotest.test_case "rejects" `Quick test_sp_rejects;
          Alcotest.test_case "synthetic-smoke" `Quick test_sp_synthetic_smoke;
        ] );
      ( "stress-factors",
        [
          Alcotest.test_case "weighted" `Quick test_fx_weighted;
          Alcotest.test_case "curve-pc" `Quick test_fx_curve_pc;
          Alcotest.test_case "diff-ratio-lag-z" `Quick test_fx_diff_ratio_lag_z;
          Alcotest.test_case "rejects" `Quick test_fx_rejects;
          Alcotest.test_case "panel-order" `Quick test_fx_build_panel_order;
          Alcotest.test_case "mvp-smoke" `Quick test_fx_mvp_smoke;
        ] );
      ( "orthogonalize",
        [
          Alcotest.test_case "goldens" `Quick test_orth_goldens;
          Alcotest.test_case "rejects" `Quick test_orth_rejects;
        ] );
      ( "stress-model",
        [
          Alcotest.test_case "ridge-goldens" `Quick test_ridge_goldens;
          Alcotest.test_case "cv-recovery" `Quick test_cv_recovery;
          Alcotest.test_case "mvp-smoke" `Quick test_stress_model_mvp_smoke;
        ] );
      ( "stress-scenarios",
        [
          Alcotest.test_case "complete" `Quick test_st_complete;
          Alcotest.test_case "translate" `Quick test_st_translate;
          Alcotest.test_case "spread-shift-pricing" `Quick
            test_st_spread_shift_pricing;
          Alcotest.test_case "macro-rows" `Quick test_st_macro_rows;
          Alcotest.test_case "config-macro" `Quick test_config_macro_roundtrip;
          Alcotest.test_case "fit-targets" `Quick test_macro_fit_targets;
          Alcotest.test_case "pg-extract" `Quick test_pg_stress_extract;
          Alcotest.test_case "fit-mini-smoke" `Quick test_macro_fit_mini_smoke;
          Alcotest.test_case "val-benchmarks" `Quick test_val_benchmarks;
          Alcotest.test_case "val-window-bt" `Quick test_val_window_backtest;
          Alcotest.test_case "val-churn" `Quick test_val_churn;
          Alcotest.test_case "val-window-bt-kind-id" `Quick
            test_val_window_backtest_kind_id;
          Alcotest.test_case "val-missing-date" `Quick
            test_val_benchmark_missing_date;
          Alcotest.test_case "val-pearson-zero-var" `Quick
            test_val_pearson_zero_variance;
          Alcotest.test_case "val-nonpositive-level" `Quick
            test_val_nonpositive_level;
          Alcotest.test_case "val-smoke" `Quick test_val_smoke;
        ] );
    ]

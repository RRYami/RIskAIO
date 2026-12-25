(** RIS-14: corporate-bond rates leg in macro stress.

    Corporate bonds discount on their ISSUER:/RATING: curve. [Macro_fit] emits
    both the residual-spread [Credit_curve] target and the benchmark's 12
    [Curve_tenor] targets; [Stress.translate] maps the benchmark rates leg onto
    [IR:<credit_curve>:<tenor>] while the residual spread stays in
    [spread_shift], with no double counting. *)

open Risk_core
open Risk_engine

let money = Money.decimal_of_string
let eps9 = Alcotest.float 1e-9
let issuer = "ISSUER:US energy co 0:USD"
let swap_bench = "SWAP:USD"
let tenor_names = List.map fst Marketdata.tenors
let start = Calendar.of_string "2024-01-02"
let dates40 = Array.init 40 (fun i -> Calendar.add_business_days start i)

let curve_rows ?(slope = 0.) dates cid base =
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

let base_bundle ~dates ~curves () : Marketdata.bundle =
  let last = dates.(Array.length dates - 1) in
  {
    prices =
      [
        {
          Marketdata.instrument_id = "DUMMY";
          date = last;
          close = money "100.00";
          currency = "USD";
        };
      ];
    fx =
      List.concat_map
        (fun date ->
          [
            { Marketdata.date; currency = "EUR"; rate_to_eur = money "1.0" };
            { Marketdata.date; currency = "USD"; rate_to_eur = money "0.92" };
          ])
        (Array.to_list dates);
    curves;
    vols = [];
    spreads = [];
    dividends = [];
  }

let instrument iid ty ccy terms : Refdata.instrument_record =
  {
    instrument_id = iid;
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

let corp_terms () =
  [
    ("maturity", `String "2027-03-01");
    ("coupon_rate", `Float 0.045);
    ("coupon_frequency", `Int 2);
    ("country", `String "US");
    ("issuer", `String "US energy co 0");
    ("issuer_rating", `String "BBB");
    ("bond_rating", `String "BBB");
    ("par_value", `Float 100.0);
    ("issue_date", `String "2020-03-01");
  ]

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

let book_of_bundle bundle as_of holdings instruments base =
  let state = Market.market_state bundle as_of in
  Pricing.build_book holdings instruments state base None

let corp_book bundle =
  let as_of = dates40.(Array.length dates40 - 1) in
  let inst = instrument "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  book_of_bundle bundle as_of [ holding "C1" "5" ] [ ("C1", inst) ] "USD"

let corp_bundle ?(benchmark = swap_bench) ?(extra_curves = []) () =
  let curves =
    curve_rows dates40 issuer 0.045 ~slope:0.0002
    @ curve_rows dates40 benchmark 0.03
    @ extra_curves
  in
  base_bundle ~dates:dates40 ~curves ()

let has_target (targets : Stress_model.target list) kind id =
  List.exists
    (fun (t : Stress_model.target) -> t.kind = kind && t.id = id)
    targets

let target_ids (targets : Stress_model.target list) =
  List.map (fun (t : Stress_model.target) -> t.id) targets

(* --- test model helpers ------------------------------------------------- *)

let one_factor_orth () =
  let ids = [| "F1" |] in
  let values = [| [| -1. |]; [| 0. |]; [| 1. |]; [| 2. |] |] in
  Orthogonalize.orthogonalize ids values

let st_fit kind id value =
  let beta_orig = [| value |] in
  Stress_model.
    {
      target_kind = kind;
      target_id = id;
      beta_z = Array.copy beta_orig;
      beta_orig;
      se_orig = [| 0. |];
      attrib = [| 0. |];
      mean_y = 0.;
      sigma = 0.;
      r2 = 0.;
    }

let model_of_fits fits =
  let orth = one_factor_orth () in
  Stress_model.{ orth; lambda = 0.; fits }

let dx_one = [| 1. |]

let benchmark_fits bench value =
  List.map
    (fun tenor -> st_fit Stress_model.Curve_tenor (bench ^ ":" ^ tenor) value)
    tenor_names

let credit_fit value = st_fit Stress_model.Credit_curve issuer value
let engine_shock tr name = List.assoc_opt name tr.Stress.engine_shocks

let has_prefix_shock prefix tr =
  List.exists
    (fun (n, _) ->
      String.length n >= String.length prefix
      && String.sub n 0 (String.length prefix) = prefix)
    tr.Stress.engine_shocks

let factors_for_book bundle book =
  Market.build_factors bundle ~equity_ids:(Pricing.equity_ids book)
    ~fx_ccys:(Pricing.currencies book) ~curve_ccys:(Pricing.curve_ids book)
    ~history_days:(Some 1)

let zero_of_factors factors = Array.make (Market.size factors) 0.

let pnl_of_values pricer ~vec ~spread_shift =
  let v0 = Pricing.base_values pricer in
  let v1 = (Pricing.values pricer [| vec |] ~spread_shift ()).(0) in
  let sum a = Array.fold_left ( +. ) 0. a in
  sum v1 -. sum v0

(* --- a. target construction -------------------------------------------- *)

let test_build_targets_corp_benchmark () =
  let bundle = corp_bundle () in
  let book = corp_book bundle in
  let fp : Factors.factor_panel =
    Factors.
      {
        ids = [| "F1" |];
        dates = dates40;
        values = Array.make_matrix (Array.length dates40) 1 0.;
      }
  in
  let links = Macro_fit.credit_rate_links bundle book in
  Alcotest.check
    (Alcotest.list (Alcotest.pair Alcotest.string Alcotest.string))
    "links"
    [ (issuer, swap_bench) ]
    links;
  let fp', targets = Macro_fit.build_targets bundle book fp in
  Alcotest.check Alcotest.int "aligned" 39 (Array.length fp'.dates);
  Alcotest.check Alcotest.bool "credit-target" true
    (has_target targets Stress_model.Credit_curve issuer);
  List.iter
    (fun tenor ->
      Alcotest.check Alcotest.bool ("bench-tenor-" ^ tenor) true
        (has_target targets Stress_model.Curve_tenor (swap_bench ^ ":" ^ tenor)))
    tenor_names;
  (* no Curve_tenor target directly on the credit curve *)
  Alcotest.check Alcotest.bool "no-credit-tenor" false
    (List.exists
       (fun (t : Stress_model.target) ->
         t.kind = Stress_model.Curve_tenor
         && String.length t.id > String.length issuer
         && String.sub t.id 0 (String.length issuer) = issuer)
       targets);
  let ids = target_ids targets in
  Alcotest.check Alcotest.int "unique-ids" (List.length ids)
    (List.length (List.sort_uniq String.compare ids));
  (* configured BAMLC benchmark present *)
  let baml = "BAMLC0A0CM:USD" in
  let bundle_baml =
    corp_bundle ~benchmark:swap_bench
      ~extra_curves:(curve_rows dates40 baml 0.04)
      ()
  in
  let book_baml = corp_book bundle_baml in
  let policy : Curve_policy.config =
    { credit_benchmarks = [ ("USD", [ baml ]) ] }
  in
  let default_links = Macro_fit.credit_rate_links bundle_baml book_baml in
  Alcotest.check
    (Alcotest.list (Alcotest.pair Alcotest.string Alcotest.string))
    "default-ignores-unconfigured-baml"
    [ (issuer, swap_bench) ]
    default_links;
  let baml_links =
    Macro_fit.credit_rate_links ~curve_policy:policy bundle_baml book_baml
  in
  Alcotest.check
    (Alcotest.list (Alcotest.pair Alcotest.string Alcotest.string))
    "configured-baml-links"
    [ (issuer, baml) ]
    baml_links;
  let _, baml_targets =
    Macro_fit.build_targets ~curve_policy:policy bundle_baml book_baml fp
  in
  Alcotest.check Alcotest.bool "baml-credit-target" true
    (has_target baml_targets Stress_model.Credit_curve issuer);
  List.iter
    (fun tenor ->
      Alcotest.check Alcotest.bool ("baml-tenor-" ^ tenor) true
        (has_target baml_targets Stress_model.Curve_tenor (baml ^ ":" ^ tenor)))
    tenor_names;
  Alcotest.check Alcotest.bool "no-swap-bench-targets" false
    (List.exists
       (fun (t : Stress_model.target) ->
         t.kind = Stress_model.Curve_tenor
         && String.length t.id > String.length swap_bench
         && String.sub t.id 0 (String.length swap_bench) = swap_bench)
       baml_targets);
  let ids = target_ids baml_targets in
  Alcotest.check Alcotest.int "baml-unique-ids" (List.length ids)
    (List.length (List.sort_uniq String.compare ids))

let test_build_targets_mixed_no_dupes () =
  (* Benchmark GOV:US:USD is itself a book curve (government bond): the
     benchmark tenor targets already exist and must not be duplicated. *)
  let gov_bundle =
    let curves =
      curve_rows dates40 issuer 0.045 ~slope:0.0002
      @ curve_rows dates40 "GOV:US:USD" 0.03
    in
    base_bundle ~dates:dates40 ~curves ()
  in
  let as_of = dates40.(Array.length dates40 - 1) in
  let corp = instrument "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let gov = instrument "G1" Refdata.Gov_bond "USD" (gov_terms "US") in
  let book =
    book_of_bundle gov_bundle as_of
      [ holding "C1" "5"; holding "G1" "3" ]
      [ ("C1", corp); ("G1", gov) ]
      "USD"
  in
  let fp : Factors.factor_panel =
    Factors.
      {
        ids = [| "F1" |];
        dates = dates40;
        values = Array.make_matrix (Array.length dates40) 1 0.;
      }
  in
  let _, targets = Macro_fit.build_targets gov_bundle book fp in
  Alcotest.check Alcotest.bool "credit" true
    (has_target targets Stress_model.Credit_curve issuer);
  List.iter
    (fun tenor ->
      Alcotest.check Alcotest.bool ("gov-tenor-" ^ tenor) true
        (has_target targets Stress_model.Curve_tenor ("GOV:US:USD:" ^ tenor)))
    tenor_names;
  let ids = target_ids targets in
  Alcotest.check Alcotest.int "unique-ids" (List.length ids)
    (List.length (List.sort_uniq String.compare ids));
  Alcotest.check
    (Alcotest.list (Alcotest.pair Alcotest.string Alcotest.string))
    "links"
    [ (issuer, "GOV:US:USD") ]
    (Macro_fit.credit_rate_links gov_bundle book)

(* --- b/c/d/f. translation + repricing ---------------------------------- *)

let test_corp_rates_leg_repricing () =
  let bundle = corp_bundle () in
  let book = corp_book bundle in
  let factors = factors_for_book bundle book in
  let as_of = dates40.(Array.length dates40 - 1) in
  let pricer =
    Pricing.make_pricer book (Market.market_state bundle as_of) factors
  in
  let credits = [ (issuer, swap_bench) ] in
  let book_curves = Pricing.curve_ids book in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "book-curves" [ issuer ] book_curves;

  (* b. pure +100bp benchmark rates shock, zero residual spread *)
  let model_b =
    model_of_fits (benchmark_fits swap_bench 0.01 @ [ credit_fit 0.0 ])
  in
  let tr_b =
    Stress.translate ~credit_rates:credits ~book_curves model_b dx_one
  in
  List.iter
    (fun tenor ->
      match engine_shock tr_b ("IR:" ^ issuer ^ ":" ^ tenor) with
      | Some v -> Alcotest.check eps9 ("rates-ir-" ^ tenor) 0.01 v
      | None -> Alcotest.failf "missing translated IR shock for %s" tenor)
    tenor_names;
  Alcotest.check Alcotest.bool "no-benchmark-ir-leak" false
    (has_prefix_shock ("IR:" ^ swap_bench ^ ":") tr_b);
  let vec_b = Stress.to_engine_vector tr_b factors.names in
  let pnl_b =
    pnl_of_values pricer ~vec:vec_b ~spread_shift:tr_b.Stress.spread_shift
  in
  Alcotest.check Alcotest.bool "rates-pnl-nonzero" true (pnl_b < 0.);
  let e = Pricing.exposures pricer in
  let dv01 = e.Pricing.dv01.(0) in
  Alcotest.check Alcotest.bool "dv01-positive" true (dv01 > 0.);
  let expected = -.dv01 *. 100. in
  Alcotest.check Alcotest.bool "rates-pnl-near-dv01" true
    (abs_float (pnl_b -. expected) <= 0.02 *. abs_float expected);

  (* c. pure +100bp residual spread shock *)
  let model_c =
    model_of_fits (benchmark_fits swap_bench 0.0 @ [ credit_fit 0.01 ])
  in
  let tr_c =
    Stress.translate ~credit_rates:credits ~book_curves model_c dx_one
  in
  let vec_c = Stress.to_engine_vector tr_c factors.names in
  let pnl_c =
    pnl_of_values pricer ~vec:vec_c ~spread_shift:tr_c.Stress.spread_shift
  in
  let zero = zero_of_factors factors in
  let pnl_c_direct =
    pnl_of_values pricer ~vec:zero ~spread_shift:[ (issuer, 0.01) ]
  in
  Alcotest.check (Alcotest.float 1e-12) "spread-pnl-matches-direct" pnl_c_direct
    pnl_c;
  Alcotest.check Alcotest.bool "spread-pnl-nonzero" true (pnl_c < 0.);

  (* d. combined rates +100bp and spread +100bp *)
  let model_d =
    model_of_fits (benchmark_fits swap_bench 0.01 @ [ credit_fit 0.01 ])
  in
  let tr_d =
    Stress.translate ~credit_rates:credits ~book_curves model_d dx_one
  in
  let vec_d = Stress.to_engine_vector tr_d factors.names in
  let pnl_d =
    pnl_of_values pricer ~vec:vec_d ~spread_shift:tr_d.Stress.spread_shift
  in
  let direct_vec = Array.copy zero in
  List.iter
    (fun tenor ->
      let j = Market.factor_index factors ("IR:" ^ issuer ^ ":" ^ tenor) in
      direct_vec.(j) <- 0.01)
    tenor_names;
  let pnl_d_direct =
    pnl_of_values pricer ~vec:direct_vec ~spread_shift:[ (issuer, 0.01) ]
  in
  Alcotest.check (Alcotest.float 1e-8) "combined-matches-direct" pnl_d_direct
    pnl_d;
  Alcotest.check Alcotest.bool "combined-near-sum" true
    (abs_float (pnl_d -. (pnl_b +. pnl_c))
    <= 0.01 *. (abs_float pnl_d +. abs_float (pnl_b +. pnl_c)));

  (* e. default translate keeps legacy behaviour (no credit rates leg) *)
  let tr_default = Stress.translate model_b dx_one in
  Alcotest.check Alcotest.bool "default-no-credit-ir" false
    (has_prefix_shock ("IR:" ^ issuer ^ ":") tr_default);
  Alcotest.check Alcotest.bool "default-still-emits-bench" true
    (has_prefix_shock ("IR:" ^ swap_bench ^ ":") tr_default);
  Alcotest.check (Alcotest.float 1e-12) "default-spread-zero" 0.
    (List.assoc issuer tr_default.Stress.spread_shift);

  (* f. mixed book: benchmark is a book curve (GOV:US:USD government bond) *)
  let gov_bundle =
    base_bundle ~dates:dates40
      ~curves:
        (curve_rows dates40 issuer 0.045 ~slope:0.0002
        @ curve_rows dates40 "GOV:US:USD" 0.03)
      ()
  in
  let corp = instrument "C1" Refdata.Corp_bond "USD" (corp_terms ()) in
  let gov = instrument "G1" Refdata.Gov_bond "USD" (gov_terms "US") in
  let mixed_book =
    book_of_bundle gov_bundle as_of
      [ holding "C1" "5"; holding "G1" "3" ]
      [ ("C1", corp); ("G1", gov) ]
      "USD"
  in
  let mixed_factors = factors_for_book gov_bundle mixed_book in
  let mixed_credits = [ (issuer, "GOV:US:USD") ] in
  let mixed_curves = Pricing.curve_ids mixed_book in
  let model_f =
    model_of_fits (benchmark_fits "GOV:US:USD" 0.01 @ [ credit_fit 0.0 ])
  in
  let tr_f =
    Stress.translate ~credit_rates:mixed_credits ~book_curves:mixed_curves
      model_f dx_one
  in
  List.iter
    (fun tenor ->
      (match engine_shock tr_f ("IR:GOV:US:USD:" ^ tenor) with
      | Some v -> Alcotest.check eps9 ("mixed-gov-" ^ tenor) 0.01 v
      | None -> Alcotest.failf "missing gov IR shock for %s" tenor);
      match engine_shock tr_f ("IR:" ^ issuer ^ ":" ^ tenor) with
      | Some v -> Alcotest.check eps9 ("mixed-corp-" ^ tenor) 0.01 v
      | None -> Alcotest.failf "missing corporate IR shock for %s" tenor)
    tenor_names;
  let vec_f = Stress.to_engine_vector tr_f mixed_factors.names in
  let mixed_pricer =
    Pricing.make_pricer mixed_book
      (Market.market_state gov_bundle as_of)
      mixed_factors
  in
  let pnl_f =
    pnl_of_values mixed_pricer ~vec:vec_f ~spread_shift:tr_f.Stress.spread_shift
  in
  Alcotest.check Alcotest.bool "mixed-pnl-negative" true (pnl_f < 0.)

let test_run_macro_rows_corp_rates () =
  (* End-to-end check through Run.macro_stress_rows: a pure +100bp benchmark
     rates scenario now produces non-zero corporate bond P&L. *)
  let bundle = corp_bundle () in
  let book = corp_book bundle in
  let as_of = dates40.(Array.length dates40 - 1) in
  let state = Market.market_state bundle as_of in
  let factors = factors_for_book bundle book in
  let pricer = Pricing.make_pricer book state factors in
  let v0 = Pricing.base_values pricer in
  let nav = Array.fold_left ( +. ) 0. v0 in
  let fp =
    Factors.
      {
        ids = [| "EQ_WORLD"; "CRED_IG" |];
        dates =
          [|
            Calendar.of_string "2024-01-02";
            Calendar.of_string "2024-01-03";
            Calendar.of_string "2024-01-04";
            Calendar.of_string "2024-01-05";
          |];
        values = [| [| 1.; 1. |]; [| 0.; 1. |]; [| -1.; 0. |]; [| 0.; -2. |] |];
      }
  in
  let fits =
    List.map
      (fun tenor ->
        let beta_orig = [| 0.; 1. |] in
        Stress_model.
          {
            target_kind = Stress_model.Curve_tenor;
            target_id = swap_bench ^ ":" ^ tenor;
            beta_z = Array.copy beta_orig;
            beta_orig;
            se_orig = [| 0.; 0. |];
            attrib = [| 0.; 0. |];
            mean_y = 0.;
            sigma = 0.;
            r2 = 0.;
          })
      tenor_names
    @ [
        Stress_model.
          {
            target_kind = Stress_model.Credit_curve;
            target_id = issuer;
            beta_z = [| 0.; 0. |];
            beta_orig = [| 0.; 0. |];
            se_orig = [| 0.; 0. |];
            attrib = [| 0.; 0. |];
            mean_y = 0.;
            sigma = 0.;
            r2 = 0.;
          };
      ]
  in
  let orth = Orthogonalize.orthogonalize fp.ids fp.values in
  let macro : Run.macro_stress =
    {
      model = { orth; lambda = 0.; fits };
      factor_panel = fp;
      specs = [];
      hierarchy_version = "H1";
      data_vintage = "test";
      cv_scheme = "test";
    }
  in
  let sc : Stress.scenario =
    {
      id = "USD_RATES_UP";
      label = "USD rates +100bp";
      kind = Stress.Hypothetical;
      horizon_days = 1;
      shocks = [ { factor_id = "CRED_IG"; value = 0.01; unit = "decimal" } ];
      window = None;
    }
  in
  let rows =
    Run.macro_stress_rows ~bundle pricer book v0 nav factors macro [ sc ]
  in
  let pnl =
    List.find
      (fun (r : Run.result_row) ->
        r.measure = "pnl" && r.key = Some "USD_RATES_UP")
      rows
  in
  let e = Pricing.exposures pricer in
  let expected = -.e.Pricing.dv01.(0) *. 100. in
  (* RIS-18 (D6) ages stress repricing by the scenario horizon (macro default
     1 day, minimum 1), so the reported P&L also contains the unshocked 1-day
     roll. Remove that roll to keep checking the RIS-14 rates leg itself
     against -DV01 * 100 at the original 2% tolerance. *)
  let sum a = Array.fold_left ( +. ) 0. a in
  let zero = Array.make (Array.length factors.names) 0. in
  let roll =
    sum (Pricing.values pricer [| zero |] ~horizon_days:sc.horizon_days ()).(0)
    -. sum v0
  in
  let shock_pnl = pnl.Run.value -. roll in
  Alcotest.check Alcotest.bool "run-pnl-nonzero" true (pnl.Run.value < 0.);
  Alcotest.check Alcotest.bool "run-pnl-near-dv01" true
    (abs_float (shock_pnl -. expected) <= 0.02 *. abs_float expected)

let () =
  Alcotest.run "risk-ai-ris-14"
    [
      ( "ris-14",
        [
          Alcotest.test_case "build-targets-corp-benchmark" `Quick
            test_build_targets_corp_benchmark;
          Alcotest.test_case "build-targets-mixed-no-dupes" `Quick
            test_build_targets_mixed_no_dupes;
          Alcotest.test_case "corp-rates-leg-repricing" `Quick
            test_corp_rates_leg_repricing;
          Alcotest.test_case "run-macro-rows-corp-rates" `Quick
            test_run_macro_rows_corp_rates;
        ] );
    ]

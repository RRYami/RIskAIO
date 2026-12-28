(** RIS-17 tests: complete Greeks and sensitivities (vega, gamma, theta,
    parallel DV01 per curve, key-rate DV01). No fixtures required. *)

open Risk_core
open Risk_engine

let as_of = Calendar.of_string "2026-09-22"
let money s = Money.decimal_of_string s

let eur_base = 0.02
let eur_slope = 0.0005
let ea_base = 0.022
let usd_base = 0.035
let issuer_base = 0.04

let curve_grid curve_id base slope =
  List.map
    (fun (tenor, tenor_years) ->
      {
        Marketdata.date = as_of;
        curve_id;
        tenor;
        tenor_years;
        zero_rate = base +. (slope *. tenor_years);
      })
    Marketdata.tenors

let bundle : Marketdata.bundle =
  {
    Marketdata.prices =
      [
        {
          Marketdata.instrument_id = "EQ-EUR";
          date = as_of;
          close = money "100.00";
          currency = "EUR";
        };
      ];
    fx =
      [
        { Marketdata.date = as_of; currency = "EUR"; rate_to_eur = money "1.0" };
        {
          Marketdata.date = as_of;
          currency = "USD";
          rate_to_eur = money "0.92";
        };
      ];
    curves =
      curve_grid "GOV:EA_AAA:EUR" eur_base eur_slope
      @ curve_grid "GOV:EA:EUR" ea_base eur_slope
      @ curve_grid "GOV:US:USD" usd_base eur_slope
      @ curve_grid "ISSUER:ACME:EUR" issuer_base eur_slope;
    vols = [ { Marketdata.instrument_id = "EQ-EUR"; atm_vol_30d = 0.25 } ];
    spreads = [];
    dividends =
      [ { Marketdata.instrument_id = "EQ-EUR"; dividend_yield = 0.01 } ];
  }

let curve_rate cid t =
  let base, slope =
    match cid with
    | "GOV:EA_AAA:EUR" -> (eur_base, eur_slope)
    | "GOV:EA:EUR" -> (ea_base, eur_slope)
    | "GOV:US:USD" -> (usd_base, eur_slope)
    | "ISSUER:ACME:EUR" -> (issuer_base, eur_slope)
    | _ -> Alcotest.failf "unknown test curve %s" cid
  in
  let first_tenor = snd (List.hd Marketdata.tenors) in
  let last_tenor = snd (List.hd (List.rev Marketdata.tenors)) in
  let tc = Float.min (Float.max t first_tenor) last_tenor in
  base +. (slope *. tc)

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

let option_terms ?(call_put = "CALL") ?(style = "EUROPEAN")
    ?(expiry = "2027-09-22") ?(underlying = "EQ-EUR") () =
  [
    ("underlying_instrument_id", `String underlying);
    ("strike", `Float 100.0);
    ("expiry", `String expiry);
    ("call_put", `String call_put);
    ("style", `String style);
    ("multiplier", `Float 100.0);
  ]

let future_terms ?(underlying = "EQ-EUR") ?(expiry = "2027-12-17") () =
  [
    ("underlying_instrument_id", `String underlying);
    ("multiplier", `Float 10.0);
    ("expiry", `String expiry);
  ]

let gov_terms ?(maturity = "2031-09-22") ?(coupon_rate = 0.025)
    ?(coupon_frequency = 1) ?(country = "EA_AAA") ?(issuer = "EA_AAA")
    ?(issuer_rating = "AAA") ?(bond_rating = "AAA") () =
  [
    ("maturity", `String maturity);
    ("issue_date", `String "2021-09-22");
    ("coupon_rate", `Float coupon_rate);
    ("coupon_frequency", `Int coupon_frequency);
    ("par_value", `Float 100.0);
    ("country", `String country);
    ("issuer", `String issuer);
    ("issuer_rating", `String issuer_rating);
    ("bond_rating", `String bond_rating);
  ]

let corp_terms () =
  [
    ("maturity", `String "2033-09-22");
    ("issue_date", `String "2021-09-22");
    ("coupon_rate", `Float 0.05);
    ("coupon_frequency", `Int 2);
    ("par_value", `Float 100.0);
    ("country", `String "EA");
    ("issuer", `String "ACME");
    ("issuer_rating", `String "BBB");
    ("bond_rating", `String "BBB");
  ]

let fx_forward_terms ~buy_ccy ~sell_ccy ~buy_notional ~sell_notional
    ~settlement () =
  [
    ("buy_currency", `String buy_ccy);
    ("sell_currency", `String sell_ccy);
    ("buy_notional", `String buy_notional);
    ("sell_notional", `String sell_notional);
    ("settlement_date", `String settlement);
  ]

let eq_inst = instrument "EQ-EUR" Refdata.Equity "EUR" []

let mk_book instruments holdings =
  let state = Market.market_state bundle as_of in
  let book = Pricing.build_book holdings instruments state "EUR" None in
  let factors =
    Market.build_factors bundle ~equity_ids:(Pricing.equity_ids book)
      ~fx_ccys:(Pricing.currencies book) ~curve_ccys:(Pricing.curve_ids book)
      ~history_days:None
  in
  let pricer = Pricing.make_pricer book state factors in
  (book, state, factors, pricer)

let check_rel name expected actual tol =
  let diff = abs_float (actual -. expected) in
  let scale = Float.max (abs_float expected) 1e-12 in
  if not (diff <= tol *. scale) then
    Alcotest.failf "%s: expected %.12g, got %.12g (rel %.3e, tol %.3e)" name
      expected actual (diff /. scale) tol

let normal_pdf x = exp (-.0.5 *. x *. x) /. sqrt (2. *. Float.pi)

let bs_d1 ~s ~k ~t ~r ~q ~sigma =
  (Float.log (s /. k) +. ((r -. q +. (0.5 *. sigma *. sigma)) *. t))
  /. (sigma *. sqrt t)

let analytic_vega ~s ~k ~t ~r ~q ~sigma ~contracts =
  let d1 = bs_d1 ~s ~k ~t ~r ~q ~sigma in
  s *. exp (-.q *. t) *. normal_pdf d1 *. sqrt t /. 100. *. contracts

let analytic_cash_gamma ~s ~k ~t ~r ~q ~sigma ~contracts =
  let d1 = bs_d1 ~s ~k ~t ~r ~q ~sigma in
  let raw_gamma =
    exp (-.q *. t) *. normal_pdf d1 /. (s *. sigma *. sqrt t)
  in
  0.5 *. raw_gamma *. ((0.01 *. s) ** 2.) *. contracts

let find_option book ~call style =
  match
    List.find_opt
      (fun (o : Pricing.option_spec) -> o.call = call && o.style = style)
      book.Pricing.options
  with
  | Some o -> o
  | None ->
      Alcotest.failf "missing option call=%b style=%s" call style

let euro_options_book () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "OPT-CALL",
        instrument "OPT-CALL" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"CALL" ~style:"EUROPEAN" ()) );
      ( "OPT-PUT",
        instrument "OPT-PUT" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"PUT" ~style:"EUROPEAN" ()) );
    ]
  in
  let holdings = [ holding "OPT-CALL" "1"; holding "OPT-PUT" "1" ] in
  mk_book instruments holdings

let test_european_vega () =
  let book, _state, _factors, pricer = euro_options_book () in
  let e = Pricing.exposures pricer in
  let expiry = Calendar.of_string "2027-09-22" in
  let t =
    float_of_int (Calendar.business_days_between as_of expiry) /. 252.
  in
  let r = curve_rate "GOV:EA_AAA:EUR" t in
  let expected =
    analytic_vega ~s:100. ~k:100. ~t ~r ~q:0.01 ~sigma:0.25 ~contracts:100.
  in
  List.iter
    (fun call ->
      let o = find_option book ~call "EUROPEAN" in
      check_rel
        (Printf.sprintf "european-vega-%s" (if call then "call" else "put"))
        expected e.Pricing.vega.(o.Pricing.pos) 1e-4)
    [ true; false ]

let test_american_vega () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "OPT-AMER",
        instrument "OPT-AMER" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"CALL" ~style:"AMERICAN" ()) );
    ]
  in
  let book, _state, factors, pricer =
    mk_book instruments [ holding "OPT-AMER" "1" ]
  in
  let e = Pricing.exposures pricer in
  let o = find_option book ~call:true "AMERICAN" in
  let k = Market.size factors in
  let zero = [| Array.make k 0. |] in
  let v_plus =
    (Pricing.values pricer zero ~vol_shift:[ ("EQ-EUR", 0.001) ] ()).(0).(o.pos)
  in
  let v_minus =
    (Pricing.values pricer zero ~vol_shift:[ ("EQ-EUR", -0.001) ] ()).(0).(o.pos)
  in
  let fd_vega = (v_plus -. v_minus) /. (2. *. 0.001) *. 0.01 in
  check_rel "american-vega-vs-0.1pt-fd" fd_vega e.vega.(o.pos) 1e-3

let test_european_gamma () =
  let book, _state, _factors, pricer = euro_options_book () in
  let e = Pricing.exposures pricer in
  let expiry = Calendar.of_string "2027-09-22" in
  let t =
    float_of_int (Calendar.business_days_between as_of expiry) /. 252.
  in
  let r = curve_rate "GOV:EA_AAA:EUR" t in
  let expected =
    analytic_cash_gamma ~s:100. ~k:100. ~t ~r ~q:0.01 ~sigma:0.25
      ~contracts:100.
  in
  List.iter
    (fun call ->
      let o = find_option book ~call "EUROPEAN" in
      check_rel
        (Printf.sprintf "european-gamma-%s" (if call then "call" else "put"))
        expected e.Pricing.gamma.(o.Pricing.pos) 1e-3)
    [ true; false ]

let test_theta_sign () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "OPT-EUR-CALL",
        instrument "OPT-EUR-CALL" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"CALL" ~style:"EUROPEAN" ()) );
      ( "OPT-AMER-CALL",
        instrument "OPT-AMER-CALL" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"CALL" ~style:"AMERICAN" ()) );
    ]
  in
  let holdings =
    [ holding "OPT-EUR-CALL" "1"; holding "OPT-AMER-CALL" "1" ]
  in
  let book, _state, _factors, pricer = mk_book instruments holdings in
  let e = Pricing.exposures pricer in
  let euro = find_option book ~call:true "EUROPEAN" in
  let amer = find_option book ~call:true "AMERICAN" in
  if not (e.Pricing.theta.(euro.pos) < 0.) then
    Alcotest.failf "european ATM call theta should be < 0, got %.12g"
      e.Pricing.theta.(euro.pos);
  if not (e.Pricing.theta.(amer.pos) < 0.) then
    Alcotest.failf "american ATM call theta should be < 0, got %.12g"
      e.Pricing.theta.(amer.pos)

let test_fx_forward_dv01 () =
  let instruments =
    [
      ( "FX-EURUSD",
        instrument "FX-EURUSD" Refdata.Fx_forward "EUR"
          (fx_forward_terms ~buy_ccy:"EUR" ~sell_ccy:"USD"
             ~buy_notional:"1000000.00" ~sell_notional:"1087654.321"
             ~settlement:"2027-03-17" ()) );
      ( "FX-USDEUR",
        instrument "FX-USDEUR" Refdata.Fx_forward "EUR"
          (fx_forward_terms ~buy_ccy:"USD" ~sell_ccy:"EUR"
             ~buy_notional:"1000000.00" ~sell_notional:"900000.00"
             ~settlement:"2027-03-17" ()) );
    ]
  in
  let holdings = [ holding "FX-EURUSD" "1"; holding "FX-USDEUR" "1" ] in
  let book, state, _factors, pricer = mk_book instruments holdings in
  let e = Pricing.exposures pricer in
  let base_fx = List.assoc "EUR" state.Market.fx in
  let leg_dv01 pos cid =
    match
      List.find_opt
        (fun (p, c, _) -> p = pos && c = cid)
        e.Pricing.dv01_by_curve
    with
    | Some (_, _, v) -> v
    | None ->
        Alcotest.failf "missing dv01_by_curve for pos=%d curve=%s" pos cid
  in
  let settlement = Calendar.of_string "2027-03-17" in
  let t =
    float_of_int (Calendar.to_ordinal settlement - Calendar.to_ordinal as_of)
    /. 365.
  in
  let check_fwd label (f : Pricing.fx_forward_spec) =
    let fx_buy = List.assoc f.buy_ccy state.Market.fx in
    let fx_sell = List.assoc f.sell_ccy state.Market.fx in
    let df_buy = exp (-.curve_rate f.buy_curve t *. t) in
    let df_sell = exp (-.curve_rate f.sell_curve t *. t) in
    let exp_buy =
      f.contracts *. f.buy_notional *. t *. df_buy *. fx_buy /. base_fx *. 1e-4
    in
    let exp_sell =
      -.(f.contracts *. f.sell_notional *. t *. df_sell *. fx_sell /. base_fx
        *. 1e-4)
    in
    check_rel (label ^ "-buy-leg") exp_buy
      (leg_dv01 f.pos f.buy_curve) 1e-4;
    check_rel (label ^ "-sell-leg") exp_sell
      (leg_dv01 f.pos f.sell_curve) 1e-4;
    let n_entries =
      List.length
        (List.filter (fun (p, _, _) -> p = f.pos) e.Pricing.dv01_by_curve)
    in
    let n_expected =
      if f.buy_curve = f.sell_curve then 1 else 2
    in
    if n_entries <> n_expected then
      Alcotest.failf "%s: got %d per-curve DV01 entries, expected %d" label
        n_entries n_expected;
    check_rel (label ^ "-sum-curves") e.Pricing.dv01.(f.pos)
      (leg_dv01 f.pos f.buy_curve +. leg_dv01 f.pos f.sell_curve) 1e-12
  in
  List.iter
    (fun (f : Pricing.fx_forward_spec) ->
      let label =
        Printf.sprintf "fx-%s%s" f.buy_ccy f.sell_ccy
      in
      check_fwd label f)
    book.Pricing.fx_forwards

let test_futures_dv01 () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "FUT-EUR",
        instrument "FUT-EUR" Refdata.Future "EUR" (future_terms ()) );
    ]
  in
  let book, _state, _factors, pricer =
    mk_book instruments [ holding "FUT-EUR" "1" ]
  in
  let e = Pricing.exposures pricer in
  let f =
    match book.Pricing.futures with
    | [ f ] -> f
    | _ -> Alcotest.fail "expected one future"
  in
  let t =
    float_of_int (Calendar.business_days_between as_of (Calendar.of_string "2027-12-17"))
    /. 252.
  in
  let r = curve_rate "GOV:EA_AAA:EUR" t in
  let f0 = 100. *. exp ((r -. 0.01) *. t) in
  let expected = -.(f.Pricing.contracts *. f0 *. t *. 1e-4) in
  if not (e.Pricing.dv01.(f.pos) < 0.) then
    Alcotest.failf "long future DV01 should be negative, got %.12g"
      e.Pricing.dv01.(f.pos);
  check_rel "futures-dv01" expected e.Pricing.dv01.(f.pos) 0.02

let bonds_book () =
  let instruments =
    [
      ( "GOV-AAA-5Y",
        instrument "GOV-AAA-5Y" Refdata.Gov_bond "EUR"
          (gov_terms ~maturity:"2031-09-22" ~coupon_rate:0.025
             ~coupon_frequency:1 ~country:"EA_AAA" ~issuer:"EA_AAA" ()) );
      ( "GOV-EA-10Y",
        instrument "GOV-EA-10Y" Refdata.Gov_bond "EUR"
          (gov_terms ~maturity:"2036-09-22" ~coupon_rate:0.03
             ~coupon_frequency:1 ~country:"EA" ~issuer:"EA"
             ~issuer_rating:"AA" ~bond_rating:"AA" ()) );
      ( "CORP-ACME-7Y",
        instrument "CORP-ACME-7Y" Refdata.Corp_bond "EUR" (corp_terms ()) );
    ]
  in
  let holdings =
    [
      holding "GOV-AAA-5Y" "5";
      holding "GOV-EA-10Y" "5";
      holding "CORP-ACME-7Y" "5";
    ]
  in
  mk_book instruments holdings

let test_bonds_krd_and_central () =
  let book, _state, factors, pricer = bonds_book () in
  let e = Pricing.exposures pricer in
  let k = Market.size factors in
  let zero = Array.make k 0. in
  if List.length book.Pricing.bonds <> 3 then
    Alcotest.fail "expected three bonds";
  List.iter
    (fun (b : Pricing.bond_spec) ->
      let label = Printf.sprintf "bond-%d" b.pos in
      if not e.Pricing.rate_sensitive.(b.pos) then
        Alcotest.failf "%s: expected rate_sensitive=true" label;
      let theta = e.Pricing.theta.(b.pos) in
      if not (Float.is_finite theta) then
        Alcotest.failf "%s: theta is not finite (%.17g)" label theta;
      let dv01 = e.Pricing.dv01.(b.pos) in
      if not (dv01 > 0.) then
        Alcotest.failf "%s: long bond DV01 should be > 0, got %.12g" label dv01;
      if not (Float.is_finite e.Pricing.convexity_eff.(b.pos)) then
        Alcotest.failf "%s: convexity_eff is not finite" label;
      let krd_sum =
        List.fold_left
          (fun acc (pos, _, _, v) -> if pos = b.pos then acc +. v else acc)
          0. e.Pricing.krd01
      in
      check_rel (label ^ "-krd-sum") dv01 krd_sum 1e-6;
      let curve_sum =
        List.fold_left
          (fun acc (pos, _, v) -> if pos = b.pos then acc +. v else acc)
          0. e.Pricing.dv01_by_curve
      in
      check_rel (label ^ "-curve-sum") dv01 curve_sum 1e-9;
      let up = Array.copy zero and dn = Array.copy zero in
      List.iter
        (fun (tenor, _) ->
          let j = List.assoc ("IR:" ^ b.curve ^ ":" ^ tenor) factors.index in
          up.(j) <- 0.0001;
          dn.(j) <- -0.0001)
        Marketdata.tenors;
      let v_up = (Pricing.values pricer [| up |] ()).(0).(b.pos) in
      let v_dn = (Pricing.values pricer [| dn |] ()).(0).(b.pos) in
      let central = (v_dn -. v_up) /. 2. in
      check_rel (label ^ "-central-recompute") central dv01 1e-9)
    book.Pricing.bonds

let test_rate_sensitive_flags () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "CASH-EUR",
        instrument "CASH-EUR" Refdata.Cash "EUR" [] );
      ( "OPT-EUR",
        instrument "OPT-EUR" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"CALL" ~style:"EUROPEAN" ()) );
      ( "FUT-EUR",
        instrument "FUT-EUR" Refdata.Future "EUR" (future_terms ()) );
      ( "GOV-AAA-5Y",
        instrument "GOV-AAA-5Y" Refdata.Gov_bond "EUR"
          (gov_terms ~maturity:"2031-09-22" ~coupon_rate:0.025
             ~coupon_frequency:1 ~country:"EA_AAA" ~issuer:"EA_AAA" ()) );
      ( "FX-EURUSD",
        instrument "FX-EURUSD" Refdata.Fx_forward "EUR"
          (fx_forward_terms ~buy_ccy:"EUR" ~sell_ccy:"USD"
             ~buy_notional:"1000000.00" ~sell_notional:"1087654.321"
             ~settlement:"2027-03-17" ()) );
    ]
  in
  let holdings =
    [
      holding "EQ-EUR" "1";
      holding "CASH-EUR" "1";
      holding "OPT-EUR" "1";
      holding "FUT-EUR" "1";
      holding "GOV-AAA-5Y" "1";
      holding "FX-EURUSD" "1";
    ]
  in
  let book, _state, _factors, pricer = mk_book instruments holdings in
  let e = Pricing.exposures pricer in
  List.iter
    (fun (p : Pricing.position_info) ->
      let expected =
        match p.inst_type with
        | Refdata.Listed_option | Refdata.Gov_bond | Refdata.Corp_bond
        | Refdata.Future | Refdata.Fx_forward ->
            true
        | _ -> false
      in
      if e.Pricing.rate_sensitive.(p.index) <> expected then
        Alcotest.failf "rate_sensitive flag mismatch for %s (%s)"
          p.instrument_id
          (Refdata.string_of_inst_type p.inst_type);
      if not expected then (
        if e.Pricing.theta.(p.index) <> 0. then
          Alcotest.failf "theta should be 0 for %s" p.instrument_id;
        if e.Pricing.vega.(p.index) <> 0. then
          Alcotest.failf "vega should be 0 for %s" p.instrument_id;
        if e.Pricing.gamma.(p.index) <> 0. then
          Alcotest.failf "gamma should be 0 for %s" p.instrument_id))
    book.Pricing.positions

let test_exposure_rows () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "OPT-EUR",
        instrument "OPT-EUR" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"CALL" ~style:"EUROPEAN" ()) );
      ( "GOV-AAA-5Y",
        instrument "GOV-AAA-5Y" Refdata.Gov_bond "EUR"
          (gov_terms ~maturity:"2031-09-22" ~coupon_rate:0.025
             ~coupon_frequency:1 ~country:"EA_AAA" ~issuer:"EA_AAA" ()) );
    ]
  in
  let holdings = [ holding "OPT-EUR" "1"; holding "GOV-AAA-5Y" "5" ] in
  let book, _state, _factors, pricer = mk_book instruments holdings in
  let rows = Run.exposure_rows pricer book in
  let has measure slice_pred =
    List.exists
      (fun (r : Run.result_row) ->
        r.measure = measure
        && r.dimension = Some "position"
        && slice_pred r.slice)
      rows
  in
  List.iter
    (fun measure ->
      if not (has measure (fun _ -> true)) then
        Alcotest.failf "exposure_rows missing position measure %s" measure)
    [ "vega"; "gamma"; "theta"; "dv01"; "krd01" ];
  if not
       (List.exists
          (fun (r : Run.result_row) ->
            r.dimension = Some "total" && r.measure = "vega")
          rows)
  then Alcotest.fail "exposure_rows missing total vega";
  if not
       (List.exists
          (fun (r : Run.result_row) ->
            r.dimension = Some "total" && r.measure = "theta")
          rows)
  then Alcotest.fail "exposure_rows missing total theta";
  if not
       (List.exists
          (fun (r : Run.result_row) ->
            r.measure = "krd01"
            && List.mem_assoc "curve" r.slice
            && List.mem_assoc "tenor" r.slice)
          rows)
  then Alcotest.fail "exposure_rows krd01 row missing curve/tenor slice"

let test_krd_timing () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "OPT-EUR",
        instrument "OPT-EUR" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"CALL" ~style:"EUROPEAN" ()) );
      ( "FUT-EUR",
        instrument "FUT-EUR" Refdata.Future "EUR" (future_terms ()) );
      ( "GOV-AAA-5Y",
        instrument "GOV-AAA-5Y" Refdata.Gov_bond "EUR"
          (gov_terms ~maturity:"2031-09-22" ~coupon_rate:0.025
             ~coupon_frequency:1 ~country:"EA_AAA" ~issuer:"EA_AAA" ()) );
      ( "CORP-ACME-7Y",
        instrument "CORP-ACME-7Y" Refdata.Corp_bond "EUR" (corp_terms ()) );
      ( "FX-EURUSD",
        instrument "FX-EURUSD" Refdata.Fx_forward "EUR"
          (fx_forward_terms ~buy_ccy:"EUR" ~sell_ccy:"USD"
             ~buy_notional:"1000000.00" ~sell_notional:"1087654.321"
             ~settlement:"2027-03-17" ()) );
    ]
  in
  let holdings =
    [
      holding "OPT-EUR" "1";
      holding "FUT-EUR" "1";
      holding "GOV-AAA-5Y" "5";
      holding "CORP-ACME-7Y" "5";
      holding "FX-EURUSD" "1";
    ]
  in
  let book, _state, _factors, pricer = mk_book instruments holdings in
  let n_iter = 10 in
  let t0 = Unix.gettimeofday () in
  for _ = 1 to n_iter do
    ignore (Pricing.exposures pricer)
  done;
  let t_exp = (Unix.gettimeofday () -. t0) /. float_of_int n_iter *. 1000. in
  let t1 = Unix.gettimeofday () in
  for _ = 1 to n_iter do
    ignore (Pricing.base_values pricer)
  done;
  let t_base =
    (Unix.gettimeofday () -. t1) /. float_of_int n_iter *. 1000.
  in
  let n_curves = List.length (Pricing.curve_ids book) in
  Printf.printf
    "KRD timing: exposures=%.3f ms, baseline base_values=%.3f ms, curves=%d, \
     krd_rows=%d\n\
     %!"
    t_exp t_base n_curves (2 * 12 * n_curves);
  if not (t_exp >= 0. && Float.is_finite t_exp) then
    Alcotest.failf "invalid timing %.17g" t_exp

let () =
  Alcotest.run "ris-17-greeks"
    [
      ( "ris-17",
        [
          Alcotest.test_case "european-vega" `Quick test_european_vega;
          Alcotest.test_case "american-vega" `Quick test_american_vega;
          Alcotest.test_case "european-gamma" `Quick test_european_gamma;
          Alcotest.test_case "theta-sign" `Quick test_theta_sign;
          Alcotest.test_case "fx-forward-dv01" `Quick test_fx_forward_dv01;
          Alcotest.test_case "futures-dv01" `Quick test_futures_dv01;
          Alcotest.test_case "bonds-krd-and-central" `Quick
            test_bonds_krd_and_central;
          Alcotest.test_case "rate-sensitive-flags" `Quick
            test_rate_sensitive_flags;
          Alcotest.test_case "exposure-rows" `Quick test_exposure_rows;
          Alcotest.test_case "krd-timing" `Quick test_krd_timing;
        ] );
    ]

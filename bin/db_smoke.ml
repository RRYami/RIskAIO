(** Live Postgres end-to-end smoke check: read the [v_*] contract views through
    {!Risk_api.Market_pg}, verify curve identities and exact money precision,
    then build and revalue a deterministic multi-asset book (equities + US and
    euro-area government bonds) with the pure OCaml engine.

    Usage: risk-ai-db-smoke [--db-url URL] [--as-of YYYY-MM-DD] *)

open Risk_core
open Risk_engine

let failf fmt = Printf.ksprintf (fun s -> raise (Failure s)) fmt

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let check_positive_money label (m : Money.t) =
  if not (Float.is_finite (Money.float_of m)) then
    failf "%s: non-finite money value %s" label (Money.to_string m);
  if Q.compare (Money.exact_of m) Q.zero <= 0 then
    failf "%s: non-positive money value %s" label (Money.to_string m)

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

let instrument iid ty ccy terms : Refdata.instrument_record =
  {
    Refdata.instrument_id = iid;
    inst_type = ty;
    currency = ccy;
    terms;
    overlay = false;
    base_instrument_id = None;
  }

let gov_terms ~maturity ~issue_date ~coupon_rate ~coupon_frequency ~country
    ~issuer ~issuer_rating ~bond_rating =
  [
    ("maturity", `String maturity);
    ("issue_date", `String issue_date);
    ("coupon_rate", `Float coupon_rate);
    ("coupon_frequency", `Int coupon_frequency);
    ("par_value", `Float 1000.0);
    ("country", `String country);
    ("issuer", `String issuer);
    ("issuer_rating", `String issuer_rating);
    ("bond_rating", `String bond_rating);
  ]

let derivative_checks (bundle : Marketdata.bundle) as_of =
  let has_vol iid =
    List.exists
      (fun (v : Marketdata.vol_row) -> v.instrument_id = iid)
      bundle.Marketdata.vols
  in
  let has_div iid =
    List.exists
      (fun (d : Marketdata.dividend_row) -> d.instrument_id = iid)
      bundle.Marketdata.dividends
  in
  let live_spy_vol = has_vol "SPY" in
  let live_spy_div = has_div "SPY" in
  let fallback_vol = 0.20 and fallback_div = 0.015 in
  let deriv_bundle : Marketdata.bundle =
    {
      bundle with
      vols =
        (if live_spy_vol then bundle.Marketdata.vols
         else
           { Marketdata.instrument_id = "SPY"; atm_vol_30d = fallback_vol }
           :: bundle.Marketdata.vols);
      dividends =
        (if live_spy_div then bundle.Marketdata.dividends
         else
           { Marketdata.instrument_id = "SPY"; dividend_yield = fallback_div }
           :: bundle.Marketdata.dividends);
    }
  in
  let dstate = Market.market_state deriv_bundle as_of in
  let spy_spot =
    match
      List.find_opt
        (fun (r : Marketdata.price_row) ->
          r.instrument_id = "SPY" && Calendar.equal r.date as_of)
        bundle.Marketdata.prices
    with
    | Some r -> Money.float_of r.close
    | None ->
        failf "SPY price missing on %s for derivative smoke"
          (Calendar.to_string as_of)
  in
  let opt_terms ~call_put ~style ~expiry =
    [
      ("underlying_instrument_id", `String "SPY");
      ("strike", `Float spy_spot);
      ("expiry", `String expiry);
      ("call_put", `String call_put);
      ("style", `String style);
      ("multiplier", `Float 100.0);
    ]
  in
  let spy_instrument = instrument "SPY" Refdata.Etf "USD" [] in
  let opt_inst =
    instrument "RIS12_OPT_EUR" Refdata.Listed_option "EUR"
      (opt_terms ~call_put:"CALL" ~style:"AMERICAN" ~expiry:"2027-06-18")
  in
  let fut_inst =
    instrument "RIS12_FUT_EUR" Refdata.Future "EUR"
      [
        ("underlying_instrument_id", `String "SPY");
        ("multiplier", `Float 10.0);
        ("expiry", `String "2027-03-17");
      ]
  in
  let fxf_inst =
    instrument "RIS12_FXF_EURUSD" Refdata.Fx_forward "EUR"
      [
        ("buy_currency", `String "EUR");
        ("sell_currency", `String "USD");
        ("buy_notional", `String "1000000.00");
        ("sell_notional", `String "1087654.321");
        ("settlement_date", `String "2027-03-17");
      ]
  in
  let deriv_instruments =
    [
      ("SPY", spy_instrument);
      ("RIS12_OPT_EUR", opt_inst);
      ("RIS12_FUT_EUR", fut_inst);
      ("RIS12_FXF_EURUSD", fxf_inst);
    ]
  in
  let deriv_holdings =
    [
      holding "RIS12_OPT_EUR" "1";
      holding "RIS12_FUT_EUR" "1";
      holding "RIS12_FXF_EURUSD" "1";
    ]
  in
  let dbook =
    Pricing.build_book deriv_holdings deriv_instruments dstate "EUR" None
  in
  let res_pairs = Pricing.curve_resolutions dbook in
  let expect_pair label expected =
    match List.assoc_opt label res_pairs with
    | Some got when got = expected -> ()
    | Some got ->
        failf "derivative %s resolved to %s, expected %s" label got expected
    | None -> failf "missing curve resolution for derivative %s" label
  in
  expect_pair "RIS12_OPT_EUR" "GOV:EA_AAA:EUR";
  expect_pair "RIS12_FUT_EUR" "GOV:EA_AAA:EUR";
  expect_pair "RIS12_FXF_EURUSD:buy" "GOV:EA_AAA:EUR";
  expect_pair "RIS12_FXF_EURUSD:sell" "GOV:US:USD";
  let check_curve label got expected =
    if got <> expected then failf "%s is %s, expected %s" label got expected
  in
  (match dbook.Pricing.options with
  | [ (o : Pricing.option_spec) ] ->
      check_curve "derivative option discount_curve" o.Pricing.discount_curve
        "GOV:EA_AAA:EUR";
      let expiry = o.Pricing.expiry in
      if not (Calendar.equal expiry (Calendar.of_string "2027-06-18")) then
        failf "RIS12_OPT_EUR expiry is %s, expected 2027-06-18"
          (Calendar.to_string expiry);
      let cal_days = Calendar.to_ordinal expiry - Calendar.to_ordinal as_of in
      let expected_t = Float.max 0. (float_of_int cal_days /. 365.) in
      let t = Pricing.time_to_expiry ~as_of ~expiry 0 in
      if Float.abs (t -. expected_t) > 1e-15 then
        failf
          "RIS12_OPT_EUR t=%.17g differs from Act/365 calendar days / 365 \
           (%.17g, %d calendar days from %s)"
          t expected_t cal_days (Calendar.to_string as_of);
      let old_t =
        float_of_int (Calendar.business_days_between as_of expiry) /. 252.
      in
      if Float.abs (t -. old_t) <= 1e-12 then
        failf
          "RIS12_OPT_EUR t=%.17g still equals the old business-day/252 basis \
           %.17g"
          t old_t;
      Printf.printf "derivative time basis: RIS12_OPT_EUR t=%.12g (Act/365)\n%!"
        t
  | _ -> failf "expected one derivative option");
  (match dbook.Pricing.futures with
  | [ (f : Pricing.future_spec) ] ->
      check_curve "derivative future discount_curve" f.Pricing.discount_curve
        "GOV:EA_AAA:EUR"
  | _ -> failf "expected one derivative future");
  (match dbook.Pricing.fx_forwards with
  | [ (f : Pricing.fx_forward_spec) ] ->
      check_curve "derivative FX buy_curve" f.Pricing.buy_curve "GOV:EA_AAA:EUR";
      check_curve "derivative FX sell_curve" f.Pricing.sell_curve "GOV:US:USD"
  | _ -> failf "expected one derivative FX forward");
  Printf.printf "curve_resolution: %s\n%!"
    (String.concat ", " (List.map (fun (k, v) -> k ^ "=" ^ v) res_pairs));
  let spy_vol_used = List.assoc "SPY" dstate.Market.vols in
  let spy_div_used = List.assoc "SPY" dstate.Market.dividends in
  Printf.printf "derivative inputs: SPY vol=%.4f (%s), dividend=%.4f (%s)\n%!"
    spy_vol_used
    (if live_spy_vol then "live v_vols" else "in-memory fallback")
    spy_div_used
    (if live_spy_div then "live v_dividends" else "in-memory fallback");
  let dfactors =
    Market.build_factors deriv_bundle ~equity_ids:(Pricing.equity_ids dbook)
      ~fx_ccys:(Pricing.currencies dbook) ~curve_ccys:(Pricing.curve_ids dbook)
      ~history_days:None
  in
  let dpricer = Pricing.make_pricer dbook dstate dfactors in
  let dvals = Pricing.base_values dpricer in
  Array.iteri
    (fun i v ->
      if not (Float.is_finite v) then
        failf "derivative base value[%d] is not finite (%.17g)" i v)
    dvals;
  let dexpo = Pricing.exposures dpricer in
  Array.iteri
    (fun i _ ->
      List.iter
        (fun (name, arr) ->
          let x = arr.(i) in
          if not (Float.is_finite x) then
            failf "derivative exposure %s[%d] is not finite (%.17g)" name i x)
        [
          ("market_value", dexpo.Pricing.market_value);
          ("exposure", dexpo.Pricing.exposure);
          ("delta_equivalent", dexpo.Pricing.delta_equivalent);
          ("vega", dexpo.Pricing.vega);
          ("gamma", dexpo.Pricing.gamma);
          ("theta", dexpo.Pricing.theta);
          ("dv01", dexpo.Pricing.dv01);
        ])
    dvals;
  List.iter
    (fun (_, _, v) ->
      if not (Float.is_finite v) then
        failf "derivative dv01_by_curve value is not finite (%.17g)" v)
    dexpo.Pricing.dv01_by_curve;
  List.iter
    (fun (_, _, _, v) ->
      if not (Float.is_finite v) then
        failf "derivative krd01 value is not finite (%.17g)" v)
    dexpo.Pricing.krd01;
  List.iter
    (fun (ccy, v) ->
      if not (Float.is_finite v) then
        failf "derivative fx_exposure %s is not finite (%.17g)" ccy v)
    dexpo.Pricing.fx_exposure;
  let label_of_pos i =
    match
      List.find_opt
        (fun (p : Pricing.position_info) -> p.Pricing.index = i)
        dbook.Pricing.positions
    with
    | Some p -> p.Pricing.instrument_id
    | None -> Printf.sprintf "pos%d" i
  in
  Printf.printf "derivative base values: %s\n%!"
    (Array.to_list
       (Array.mapi
          (fun i v -> Printf.sprintf "%s=%.6f" (label_of_pos i) v)
          dvals)
    |> String.concat ", ");
  (match dbook.Pricing.options with
  | [ (o : Pricing.option_spec) ] ->
      let vg = dexpo.Pricing.vega.(o.Pricing.pos) in
      if not (Float.is_finite vg) then
        failf "RIS12_OPT_EUR vega is not finite (%.17g)" vg;
      if not (vg > 0.) then
        failf "RIS12_OPT_EUR vega should be > 0, got %.17g" vg;
      Printf.printf "derivative exposures: RIS12_OPT_EUR vega=%.6f\n%!" vg
  | _ -> failf "expected one derivative option for vega check");
  let check_negative label ~call_put ~style ~expiry expected =
    let neg_inst =
      instrument "RIS12_NEG_OPT" Refdata.Listed_option "EUR"
        (opt_terms ~call_put ~style ~expiry)
    in
    let ins = [ ("SPY", spy_instrument); ("RIS12_NEG_OPT", neg_inst) ] in
    let msg =
      try
        ignore
          (Pricing.build_book
             [ holding "RIS12_NEG_OPT" "1" ]
             ins dstate "EUR" None);
        failf "%s: expected Pricing.Book_error, but build_book succeeded" label
      with Pricing.Book_error problems -> String.concat " | " problems
    in
    if not (contains msg "holding row") then
      failf "%s: Book_error does not mention the holding row: %s" label msg;
    List.iter
      (fun needle ->
        if not (contains msg needle) then
          failf "%s: Book_error does not contain %S: %s" label needle msg)
      expected;
    msg
  in
  let expired_msg =
    check_negative "expired option" ~call_put:"CALL" ~style:"AMERICAN"
      ~expiry:(Calendar.to_string as_of)
      [ "expired on"; Calendar.to_string as_of ]
  in
  let callput_msg =
    check_negative "call_put=X" ~call_put:"X" ~style:"AMERICAN"
      ~expiry:"2027-06-18" [ "bad term call_put" ]
  in
  let style_msg =
    check_negative "style=Euro" ~call_put:"CALL" ~style:"Euro"
      ~expiry:"2027-06-18" [ "bad term style" ]
  in
  Printf.printf
    "negative checks: expired option -> Book_error (%s); call_put=X -> \
     Book_error (%s); style=Euro -> Book_error (%s)\n\
     %!"
    expired_msg callput_msg style_msg

let stress_scenario_roundtrip (url : string) =
  let open Lwt.Infix in
  let open Caqti_request.Infix in
  let fail_wrap f =
    Lwt.bind f (function
      | Ok v -> Lwt.return v
      | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))
  in
  let suffix =
    Printf.sprintf "%d_%d" (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1000.) mod 1_000_000_000)
  in
  let scenario_id = "RIS22C_SMOKE_" ^ suffix in
  let draft_only_id = "RIS22C_SMOKE_DRAFT_" ^ suffix in
  let factor_rate = "RATE_RIS22C_SMOKE_" ^ suffix in
  let factor_eq = "EQ_RIS22C_SMOKE_" ^ suffix in
  let spec_version = "v1_" ^ suffix in
  let begin_req = Caqti_type.(unit ->. unit) "BEGIN" in
  let rollback_req = Caqti_type.(unit ->. unit) "ROLLBACK" in
  let insert_factor_req =
    Caqti_type.(t5 string string string string string ->. unit)
      "INSERT INTO factor_definition (factor_id, spec_version, family, spec, \
       spec_hash) VALUES (?, ?, ?, ?::jsonb, ?)"
  in
  let insert_def_req =
    Caqti_type.(t7 string int string string string int string ->. unit)
      "INSERT INTO stress_scenario_def (scenario_id, version, label, \
       narrative, kind, horizon_days, status) VALUES (?, ?, ?, ?, ?, ?, ?)"
  in
  let insert_shock_req =
    Caqti_type.(t6 string int string string float string ->. unit)
      "INSERT INTO stress_scenario_shock (scenario_id, version, factor_id, \
       factor_spec_version, shock_value, unit) VALUES (?, ?, ?, ?, ?, ?)"
  in
  let load_and_check conn =
    let check_shock sc factor_id expected =
      match
        List.find_opt
          (fun (s : Stress.macro_shock) -> s.factor_id = factor_id)
          sc.Stress.shocks
      with
      | Some s ->
          if abs_float (s.value -. expected) > 1e-12 then
            failf
              "stress scenario %s: factor %s normalised to %.17g, expected \
               %.17g"
              sc.id factor_id s.value expected;
          if s.unit <> "decimal" then
            failf "stress scenario %s: factor %s unit is %S, expected decimal"
              sc.id factor_id s.unit
      | None ->
          failf "stress scenario %s: missing shock for factor %s" sc.id
            factor_id
    in
    Risk_api.Stress_pg.load_scenarios conn >>= fun scenarios ->
    let ours =
      List.filter (fun (s : Stress.scenario) -> s.id = scenario_id) scenarios
    in
    (match ours with
    | [ sc ] ->
        if sc.label <> "RIS-22c smoke approved v2" then
          failf
            "stress scenario %s loaded label %S, expected latest approved v2"
            scenario_id sc.label;
        if sc.kind <> Stress.Hypothetical then
          failf "stress scenario %s loaded wrong kind" scenario_id;
        if sc.horizon_days <> 3 then
          failf "stress scenario %s loaded horizon_days=%d, expected 3"
            scenario_id sc.horizon_days;
        check_shock sc factor_rate 0.01;
        check_shock sc factor_eq 0.05
    | [] ->
        failf "stress scenario %s (latest approved) was not loaded" scenario_id
    | _ ->
        failf
          "stress scenario %s loaded more than once (%d rows); expected only \
           the latest approved version"
          scenario_id (List.length ours));
    if List.exists (fun (s : Stress.scenario) -> s.id = draft_only_id) scenarios
    then
      failf "draft-only stress scenario %s was loaded without include_drafts"
        draft_only_id;
    Risk_api.Stress_pg.load_scenarios ~include_drafts:true conn
    >>= fun with_drafts ->
    (match
       List.find_opt
         (fun (s : Stress.scenario) -> s.id = scenario_id)
         with_drafts
     with
    | Some sc ->
        if sc.label <> "RIS-22c smoke draft v3" then
          failf
            "stress scenario %s with include_drafts loaded label %S, expected \
             draft v3"
            scenario_id sc.label;
        if sc.horizon_days <> 7 then
          failf
            "stress scenario %s with include_drafts loaded horizon_days=%d, \
             expected 7"
            scenario_id sc.horizon_days;
        check_shock sc factor_rate 0.025;
        check_shock sc factor_eq 0.09
    | None ->
        failf "draft stress scenario %s not loaded with include_drafts"
          scenario_id);
    if
      not
        (List.exists
           (fun (s : Stress.scenario) -> s.id = draft_only_id)
           with_drafts)
    then
      failf "draft-only stress scenario %s not loaded with include_drafts"
        draft_only_id;
    Lwt.return ()
  in
  Lwt_main.run
    ( Risk_api.Pg.connect url >>= fun conn ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      let exec req p = fail_wrap (C.exec req p) in
      let insert_factor fid family =
        exec insert_factor_req (fid, spec_version, family, "{}", spec_version)
      in
      let insert_def id version label horizon status =
        exec insert_def_req
          (id, version, label, "", "hypothetical", horizon, status)
      in
      let insert_shock id version fid value unit =
        exec insert_shock_req (id, version, fid, spec_version, value, unit)
      in
      let rollback () =
        Lwt.catch (fun () -> exec rollback_req ()) (fun _ -> Lwt.return ())
      in
      let body () =
        exec begin_req () >>= fun () ->
        insert_factor factor_rate "rates" >>= fun () ->
        insert_factor factor_eq "equity" >>= fun () ->
        insert_def scenario_id 1 "RIS-22c smoke approved v1" 2 "approved"
        >>= fun () ->
        insert_shock scenario_id 1 factor_rate 50. "bp_diff" >>= fun () ->
        insert_shock scenario_id 1 factor_eq 2. "pct" >>= fun () ->
        insert_def scenario_id 2 "RIS-22c smoke approved v2" 3 "approved"
        >>= fun () ->
        insert_shock scenario_id 2 factor_rate 100. "bp_diff" >>= fun () ->
        insert_shock scenario_id 2 factor_eq 5. "pct" >>= fun () ->
        insert_def scenario_id 3 "RIS-22c smoke draft v3" 7 "draft"
        >>= fun () ->
        insert_shock scenario_id 3 factor_rate 250. "bp_diff" >>= fun () ->
        insert_shock scenario_id 3 factor_eq 9. "pct" >>= fun () ->
        insert_def draft_only_id 1 "RIS-22c smoke draft only" 4 "draft"
        >>= fun () ->
        insert_shock draft_only_id 1 factor_rate 25. "bp_diff" >>= fun () ->
        load_and_check conn >>= fun () -> exec rollback_req ()
      in
      Lwt.catch body (fun exn -> rollback () >>= fun () -> Lwt.fail exn) );
  Printf.printf
    "stress_scenarios: round-trip ok (%s latest approved v2, horizon=3, \
     bp_diff 100 -> 0.01; draft v3 skipped by default)\n\
     %!"
    scenario_id

let run () =
  let db_url = ref "" and as_of_arg = ref "" in
  Arg.parse
    [
      ( "--db-url",
        Arg.Set_string db_url,
        "URL Postgres connection (defaults to DATABASE_URL)" );
      ( "--as-of",
        Arg.Set_string as_of_arg,
        "YYYY-MM-DD valuation date (defaults to latest price date)" );
    ]
    (fun arg -> failf "unexpected argument: %s" arg)
    "risk-ai-db-smoke [--db-url URL] [--as-of YYYY-MM-DD]";
  let url =
    if String.trim !db_url <> "" then String.trim !db_url
    else
      match Sys.getenv_opt "DATABASE_URL" with
      | Some s when String.trim s <> "" -> String.trim s
      | _ -> failf "missing --db-url and DATABASE_URL is not set"
  in
  let bundle =
    Lwt_main.run
      (let open Lwt.Infix in
       Risk_api.Pg.connect url >>= fun conn ->
       Risk_api.Market_pg.load_bundle conn)
  in
  if bundle.Marketdata.prices = [] then failf "v_prices is empty";
  if bundle.Marketdata.fx = [] then failf "v_fx is empty";
  if bundle.Marketdata.curves = [] then failf "v_curves is empty";
  (try Risk_db.Db.check_curve_grid bundle.Marketdata.curves
   with Invalid_argument msg -> failf "curve grid check failed: %s" msg);
  List.iter
    (fun (r : Marketdata.price_row) ->
      check_positive_money
        (Printf.sprintf "v_prices %s %s" r.instrument_id
           (Calendar.to_string r.date))
        r.close)
    bundle.Marketdata.prices;
  List.iter
    (fun (r : Marketdata.fx_row) ->
      check_positive_money
        (Printf.sprintf "v_fx %s %s" r.currency (Calendar.to_string r.date))
        r.rate_to_eur)
    bundle.Marketdata.fx;
  let as_of =
    let arg = String.trim !as_of_arg in
    if arg <> "" then
      try Calendar.of_string arg
      with _ -> failf "invalid --as-of date: %s" arg
    else
      match bundle.Marketdata.prices with
      | [] -> failf "no price dates in bundle"
      | (r : Marketdata.price_row) :: rest ->
          List.fold_left
            (fun best (x : Marketdata.price_row) ->
              if Calendar.compare x.date best > 0 then x.date else best)
            r.date rest
  in
  let curve_ids_on_as_of =
    bundle.Marketdata.curves
    |> List.filter (fun (r : Marketdata.curve_row) ->
           Calendar.equal r.date as_of)
    |> List.map (fun (r : Marketdata.curve_row) -> r.curve_id)
    |> List.sort_uniq String.compare
  in
  let has_curve id = List.mem id curve_ids_on_as_of in
  List.iter
    (fun id ->
      if not (has_curve id) then
        failf "required curve %s missing on %s (present: %s)" id
          (Calendar.to_string as_of)
          (String.concat "," curve_ids_on_as_of))
    [ "GOV:US:USD"; "GOV:EA:EUR"; "GOV:EA_AAA:EUR" ];
  List.iter
    (fun id ->
      if has_curve id then
        failf "forbidden curve %s present on %s" id (Calendar.to_string as_of))
    [ "SWAP:EUR"; "GOV:DE:EUR" ];
  let spy_close =
    match
      List.find_opt
        (fun (r : Marketdata.price_row) ->
          r.instrument_id = "SPY" && Calendar.equal r.date as_of)
        bundle.Marketdata.prices
    with
    | Some r -> r.close
    | None ->
        failf "SPY price missing on %s (needed for the smoke book)"
          (Calendar.to_string as_of)
  in
  let expected_spy = Q.of_string "512.340000" in
  if Q.compare (Money.exact_of spy_close) expected_spy <> 0 then
    failf "SPY close on %s: expected exact %s, got %s"
      (Calendar.to_string as_of) (Q.to_string expected_spy)
      (Money.to_string spy_close);
  let usd_rate_to_eur = ref (Money.decimal_of_string "0") in
  (match
     List.find_opt
       (fun (r : Marketdata.fx_row) ->
         r.currency = "USD" && Calendar.equal r.date as_of)
       bundle.Marketdata.fx
   with
  | Some r ->
      usd_rate_to_eur := r.rate_to_eur;
      let q = Money.exact_of r.rate_to_eur in
      if Q.compare q (Q.of_int 1) = 0 then
        failf "USD rate_to_eur on %s is stale 1" (Calendar.to_string as_of);
      if
        Q.compare
          (Q.abs (Q.sub (Q.mul q (Q.of_string "1.0876543210")) Q.one))
          (Q.of_string "1e-18")
        > 0
      then
        failf
          "USD rate_to_eur on %s: expected exact inverse of 1.0876543210, got \
           %s"
          (Calendar.to_string as_of)
          (Money.to_string r.rate_to_eur)
  | None ->
      failf "USD FX missing on %s (needed for the smoke book)"
        (Calendar.to_string as_of));
  let instruments =
    [
      ("SPY", instrument "SPY" Refdata.Etf "USD" []);
      ("AAPL", instrument "AAPL" Refdata.Equity "USD" []);
      ( "UST_10Y_SMOKE",
        instrument "UST_10Y_SMOKE" Refdata.Gov_bond "USD"
          (gov_terms ~maturity:"2036-12-22" ~issue_date:"2026-12-22"
             ~coupon_rate:0.04 ~coupon_frequency:2 ~country:"US"
             ~issuer:"US_TREASURY" ~issuer_rating:"AA+" ~bond_rating:"AA+") );
      ( "EA_GOV_10Y_SMOKE",
        instrument "EA_GOV_10Y_SMOKE" Refdata.Gov_bond "EUR"
          (gov_terms ~maturity:"2036-12-22" ~issue_date:"2026-12-22"
             ~coupon_rate:0.03 ~coupon_frequency:1 ~country:"EA"
             ~issuer:"EURO_AREA" ~issuer_rating:"AA" ~bond_rating:"AA") );
      ( "EA_AAA_GOV_5Y_SMOKE",
        instrument "EA_AAA_GOV_5Y_SMOKE" Refdata.Gov_bond "EUR"
          (gov_terms ~maturity:"2031-12-22" ~issue_date:"2026-12-22"
             ~coupon_rate:0.025 ~coupon_frequency:1 ~country:"EA_AAA"
             ~issuer:"EURO_AREA_AAA" ~issuer_rating:"AAA" ~bond_rating:"AAA") );
    ]
  in
  let holdings =
    [
      holding "SPY" "10";
      holding "AAPL" "20";
      holding "UST_10Y_SMOKE" "5";
      holding "EA_GOV_10Y_SMOKE" "5";
      holding "EA_AAA_GOV_5Y_SMOKE" "5";
    ]
  in
  let state = Market.market_state bundle as_of in
  let book = Pricing.build_book holdings instruments state "EUR" None in
  let expected_bond_curves = [ "GOV:EA:EUR"; "GOV:EA_AAA:EUR"; "GOV:US:USD" ] in
  let bond_curves =
    List.map (fun (b : Pricing.bond_spec) -> b.Pricing.curve) book.Pricing.bonds
    |> List.sort String.compare
  in
  if bond_curves <> expected_bond_curves then
    failf "bond curves resolved to [%s], expected [%s]"
      (String.concat "," bond_curves)
      (String.concat "," expected_bond_curves);
  let factors =
    Market.build_factors bundle ~equity_ids:(Pricing.equity_ids book)
      ~fx_ccys:(Pricing.currencies book) ~curve_ccys:(Pricing.curve_ids book)
      ~history_days:None
  in
  let pricer = Pricing.make_pricer book state factors in
  let base_values = Pricing.base_values pricer in
  let n_pos = Array.length base_values in
  if n_pos <> List.length book.Pricing.positions then
    failf "base value width %d != positions %d" n_pos
      (List.length book.Pricing.positions);
  let nav = ref 0. in
  Array.iteri
    (fun i v ->
      if not (Float.is_finite v) then
        failf "base value[%d] is not finite (%.17g)" i v;
      if not (v > 0.) then failf "base value[%d] is not positive (%.17g)" i v;
      nav := !nav +. v)
    base_values;
  if not (!nav > 0. && Float.is_finite !nav) then
    failf "total NAV is not finite positive (%.17g)" !nav;
  let bexpo = Pricing.exposures pricer in
  let max_rel = ref 0. in
  List.iter
    (fun (b : Pricing.bond_spec) ->
      let krd_sum =
        List.fold_left
          (fun acc (pos, _, _, v) ->
            if pos = b.Pricing.pos then acc +. v else acc)
          0. bexpo.Pricing.krd01
      in
      let dv01 = bexpo.Pricing.dv01.(b.Pricing.pos) in
      let diff = abs_float (krd_sum -. dv01) in
      let tol = Float.max (1e-6 *. abs_float dv01) 1e-9 in
      if not (diff <= tol) then
        failf
          "bond position %d: sum krd01 %.17g != dv01 %.17g (diff %.3g > \
           tol %.3g)"
          b.Pricing.pos krd_sum dv01 diff tol;
      let rel =
        if abs_float dv01 > 1e-12 then diff /. abs_float dv01 else 0.
      in
      if rel > !max_rel then max_rel := rel)
    book.Pricing.bonds;
  Printf.printf
    "bond exposures: %d bonds, sum krd01 ~= dv01 (max rel err %.3e)\n%!"
    (List.length book.Pricing.bonds)
    !max_rel;
  let history = factors.Market.history in
  let n_scen = Array.length history in
  if n_scen < 1 then failf "no historical scenarios built from the bundle";
  let k = Market.size factors in
  Array.iteri
    (fun i row ->
      if Array.length row <> k then
        failf "history scenario %d has width %d, expected %d" i
          (Array.length row) k)
    history;
  let hist_out = Array.make_matrix n_scen n_pos 0. in
  Pricing.values_into pricer history ~lo:0 ~hi:n_scen ~out:hist_out ();
  let hist_pnl_min = ref Float.infinity in
  let hist_pnl_max = ref Float.neg_infinity in
  for r = 0 to n_scen - 1 do
    let scen_total = ref 0. in
    for p = 0 to n_pos - 1 do
      let v = hist_out.(r).(p) in
      if not (Float.is_finite v) then
        failf "history scenario %d value[%d] is not finite (%.17g)" r p v;
      let pnl = v -. base_values.(p) in
      if not (Float.is_finite pnl) then
        failf "history scenario %d pnl[%d] is not finite (%.17g)" r p pnl;
      scen_total := !scen_total +. v
    done;
    let pnl = !scen_total -. !nav in
    if not (Float.is_finite pnl) then
      failf "history scenario %d total pnl is not finite (%.17g)" r pnl;
    hist_pnl_min := Float.min !hist_pnl_min pnl;
    hist_pnl_max := Float.max !hist_pnl_max pnl
  done;
  let eq_shock = Array.make k 0. in
  List.iter
    (fun id ->
      let j = Market.eq factors id in
      eq_shock.(j) <- Float.log 0.8)
    (Pricing.equity_ids book);
  let rate_shock = Array.make k 0. in
  List.iter
    (fun cid ->
      let cols = Market.ir factors cid in
      Array.iter (fun j -> rate_shock.(j) <- rate_shock.(j) +. 0.01) cols)
    (Pricing.curve_ids book);
  let combined = Array.init k (fun j -> eq_shock.(j) +. rate_shock.(j)) in
  let shock_rows = [| eq_shock; rate_shock; combined |] in
  let stress_out = Array.make_matrix 3 n_pos 0. in
  Pricing.values_into pricer shock_rows ~lo:0 ~hi:3 ~out:stress_out ();
  let stress_pnl row =
    let scen_total = ref 0. in
    for p = 0 to n_pos - 1 do
      let v = stress_out.(row).(p) in
      if not (Float.is_finite v) then
        failf "stress scenario %d value[%d] is not finite (%.17g)" row p v;
      let pnl = v -. base_values.(p) in
      if not (Float.is_finite pnl) then
        failf "stress scenario %d pnl[%d] is not finite (%.17g)" row p pnl;
      scen_total := !scen_total +. v
    done;
    let pnl = !scen_total -. !nav in
    if not (Float.is_finite pnl) then
      failf "stress scenario %d total pnl is not finite (%.17g)" row pnl;
    pnl
  in
  let equity_pnl = stress_pnl 0 in
  let rate_pnl = stress_pnl 1 in
  let combined_pnl = stress_pnl 2 in
  if not (equity_pnl < 0.) then
    failf "equity -20%% stress P&L should be negative, got %.17g" equity_pnl;
  if not (rate_pnl < 0.) then
    failf "rates +100bp stress P&L should be negative, got %.17g" rate_pnl;
  if not (combined_pnl < 0.) then
    failf "combined stress P&L should be negative, got %.17g" combined_pnl;
  List.iter
    (fun (pos, iid, _) ->
      let pnl = stress_out.(0).(pos) -. base_values.(pos) in
      if not (pnl < 0.) then
        failf "equity stress P&L for long %s should be negative, got %.17g" iid
          pnl)
    book.Pricing.linear;
  List.iter
    (fun (b : Pricing.bond_spec) ->
      let pnl = stress_out.(1).(b.Pricing.pos) -. base_values.(b.Pricing.pos) in
      if not (pnl < 0.) then
        failf
          "rate stress P&L for bond position %d should be negative, got %.17g"
          b.Pricing.pos pnl)
    book.Pricing.bonds;
  for p = 0 to n_pos - 1 do
    let pnl = stress_out.(2).(p) -. base_values.(p) in
    if not (pnl < 0.) then
      failf
        "combined stress P&L for long position %d should be negative, got %.17g"
        p pnl
  done;
  Printf.printf "db-smoke: as_of=%s\n%!" (Calendar.to_string as_of);
  Printf.printf
    "rows: prices=%d fx=%d curves=%d vols=%d spreads=%d dividends=%d\n%!"
    (List.length bundle.Marketdata.prices)
    (List.length bundle.Marketdata.fx)
    (List.length bundle.Marketdata.curves)
    (List.length bundle.Marketdata.vols)
    (List.length bundle.Marketdata.spreads)
    (List.length bundle.Marketdata.dividends);
  Printf.printf "curves on %s: %s\n%!" (Calendar.to_string as_of)
    (String.concat "," curve_ids_on_as_of);
  Printf.printf
    "money precision: SPY close=%s exact=%s USD rate_to_eur=%s exact=%s\n%!"
    (Money.to_string spy_close)
    (Q.to_string (Money.exact_of spy_close))
    (Money.to_string !usd_rate_to_eur)
    (Q.to_string (Money.exact_of !usd_rate_to_eur));
  Printf.printf "positions=%d factors=%d history_scenarios=%d nav=%.2f EUR\n%!"
    n_pos k n_scen !nav;
  Printf.printf "historical_pnl: min=%.2f max=%.2f EUR (scenarios=%d)\n%!"
    !hist_pnl_min !hist_pnl_max n_scen;
  Printf.printf
    "stress_pnl: equity_-20pct=%.2f rate_+100bp=%.2f combined=%.2f EUR\n%!"
    equity_pnl rate_pnl combined_pnl;
  derivative_checks bundle as_of;
  stress_scenario_roundtrip url

let () =
  try run () with
  | Pricing.Book_error problems ->
      Printf.eprintf "db-smoke: book error: %s\n%!"
        (String.concat "; " problems);
      exit 1
  | Market.Market_data_error msg ->
      Printf.eprintf "db-smoke: market data error: %s\n%!" msg;
      exit 1
  | Failure msg ->
      Printf.eprintf "db-smoke: %s\n%!" msg;
      exit 1
  | Invalid_argument msg ->
      Printf.eprintf "db-smoke: invalid argument: %s\n%!" msg;
      exit 1
  | exn ->
      Printf.eprintf "db-smoke: %s\n%!" (Printexc.to_string exn);
      exit 1

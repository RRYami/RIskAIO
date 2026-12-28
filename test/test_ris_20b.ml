(** RIS-20b tests: bond conventions (accrued interest, clean value, optional
    Act/Act ICMA YTM; decision D10). No fixtures required. *)

open Risk_core
open Risk_engine

let as_of = Calendar.of_string "2026-09-22"
let money s = Money.decimal_of_string s
let eur_base = 0.02
let eur_slope = 0.0005
let usd_base = 0.035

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
      @ curve_grid "GOV:US:USD" usd_base eur_slope;
    vols = [ { Marketdata.instrument_id = "EQ-EUR"; atm_vol_30d = 0.25 } ];
    spreads = [];
    dividends =
      [ { Marketdata.instrument_id = "EQ-EUR"; dividend_yield = 0.01 } ];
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

let bond_terms ?(maturity = "2031-06-15") ?(coupon_rate = 0.05)
    ?(coupon_frequency = 1) ?(par_value = 100.0) ?(country = "EA_AAA")
    ?(issuer = "EA_AAA") ?(issue_date = "2021-09-22") () =
  [
    ("maturity", `String maturity);
    ("issue_date", `String issue_date);
    ("coupon_rate", `Float coupon_rate);
    ("coupon_frequency", `Int coupon_frequency);
    ("par_value", `Float par_value);
    ("country", `String country);
    ("issuer", `String issuer);
    ("issuer_rating", `String "AAA");
    ("bond_rating", `String "AAA");
  ]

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

let check_abs name expected actual tol =
  let diff = abs_float (actual -. expected) in
  if not (diff <= tol) then
    Alcotest.failf "%s: expected %.15g, got %.15g (abs diff %.3e, tol %.3e)"
      name expected actual diff tol

let check_exact name expected actual =
  if expected <> actual then
    Alcotest.failf "%s: expected %.17g, got %.17g" name expected actual

let find_position (book : Pricing.book) iid =
  List.find
    (fun (p : Pricing.position_info) -> p.instrument_id = iid)
    book.positions

let find_bond (book : Pricing.book) iid =
  let p = find_position book iid in
  List.find (fun (b : Pricing.bond_spec) -> b.pos = p.index) book.bonds

let test_accrued_linear_and_coupon_date () =
  let terms =
    bond_terms ~maturity:"2031-06-15" ~coupon_rate:0.05 ~coupon_frequency:1 ()
  in
  let prev = Calendar.of_string "2026-06-15" in
  let next = Calendar.of_string "2027-06-15" in
  let period_days = Calendar.to_ordinal next - Calendar.to_ordinal prev in
  let c_period = 0.05 in
  let dates =
    [
      "2026-06-15";
      "2026-07-01";
      "2026-09-22";
      "2026-11-15";
      "2027-03-01";
      "2027-05-01";
    ]
  in
  List.iter
    (fun s ->
      let d = Calendar.of_string s in
      let days = Calendar.to_ordinal d - Calendar.to_ordinal prev in
      let ai = Pricing.bond_accrued terms d in
      let expected =
        c_period *. float_of_int days /. float_of_int period_days
      in
      check_abs ("ai-date-" ^ s) expected ai 1e-15;
      if days = 0 then check_abs ("ai-coupon-date-" ^ s) 0. ai 0.
      else
        check_abs ("ai-linear-" ^ s)
          (c_period /. float_of_int period_days)
          (ai /. float_of_int days)
          1e-15)
    dates;
  let coupon_terms =
    bond_terms ~maturity:"2031-09-22" ~coupon_rate:0.04 ~coupon_frequency:1 ()
  in
  check_abs "ai-on-coupon-date" 0. (Pricing.bond_accrued coupon_terms as_of) 0.;
  let zero_terms =
    bond_terms ~maturity:"2031-06-15" ~coupon_rate:0.0 ~coupon_frequency:1 ()
  in
  check_abs "ai-zero-coupon" 0. (Pricing.bond_accrued zero_terms as_of) 0.

let test_treasury_icma () =
  let terms =
    [
      ("maturity", `String "2020-05-15");
      ("coupon_rate", `Float 0.0875);
      ("coupon_frequency", `Int 2);
    ]
  in
  let issue = Calendar.of_string "1990-05-15" in
  let times, cfs, dates, prev = Pricing.bond_schedule terms issue in
  if List.length dates <> 60 then
    Alcotest.failf "treasury: expected 60 coupon dates, got %d"
      (List.length dates);
  if not (Calendar.equal prev issue) then
    Alcotest.failf "treasury: expected prev coupon %s, got %s"
      (Calendar.to_string issue) (Calendar.to_string prev);
  check_abs "treasury-accrued-zero" 0. (Pricing.bond_accrued terms issue) 0.;
  let w = Pricing.bond_icma_w terms issue in
  check_abs "treasury-w-one" 1. w 0.;
  let y =
    Pricing.bond_ytm ~convention:Pricing.Act_act_icma ~icma_w:w times cfs 2
      0.99057893
  in
  check_abs "treasury-icma-ytm" 0.0884 y 1e-5

let icma_price w cfs m y =
  let base = 1. +. (y /. float_of_int m) in
  let s = ref 0. in
  Array.iteri
    (fun i cf -> s := !s +. (cf /. (base ** (w +. float_of_int i))))
    cfs;
  !s

let bisect_icma w cfs m target =
  let f y = icma_price w cfs m y -. target in
  let lo = ref 0. and hi = ref 0.5 in
  for _ = 1 to 200 do
    let mid = 0.5 *. (!lo +. !hi) in
    if f mid > 0. then lo := mid else hi := mid
  done;
  0.5 *. (!lo +. !hi)

let test_mid_period_icma () =
  let terms =
    [
      ("maturity", `String "1995-11-15");
      ("coupon_rate", `Float 0.095);
      ("coupon_frequency", `Int 2);
    ]
  in
  let settlement = Calendar.of_string "1985-11-29" in
  let times, cfs, dates, prev = Pricing.bond_schedule terms settlement in
  if not (Calendar.equal prev (Calendar.of_string "1985-11-15")) then
    Alcotest.failf "mid: unexpected prev coupon %s" (Calendar.to_string prev);
  (match dates with
  | first :: _ ->
      if not (Calendar.equal first (Calendar.of_string "1986-05-15")) then
        Alcotest.failf "mid: unexpected first coupon %s"
          (Calendar.to_string first)
  | [] -> Alcotest.fail "mid: empty schedule");
  let ai = Pricing.bond_accrued terms settlement in
  (* Exact day-count value, and the published 6-decimal accrued per 100
     (0.367403) divided by 100; the published figure rounds by ~3.1e-9. *)
  check_abs "mid-ai-exact" (0.0475 *. 14. /. 181.) ai 1e-12;
  check_abs "mid-ai-published" (0.367403 /. 100.) ai 1e-8;
  let w = Pricing.bond_icma_w terms settlement in
  check_abs "mid-w" (167. /. 181.) w 1e-15;
  let target = 100.098321 /. 100. in
  let y =
    Pricing.bond_ytm ~convention:Pricing.Act_act_icma ~icma_w:w times cfs 2
      target
  in
  let y_ref = bisect_icma w cfs 2 target in
  check_abs "mid-icma-vs-bisection" y_ref y 1e-10

let sample_book () =
  let instruments =
    [
      ("EQ-EUR", instrument "EQ-EUR" Refdata.Equity "EUR" []);
      ( "BOND-MID",
        instrument "BOND-MID" Refdata.Gov_bond "EUR"
          (bond_terms ~maturity:"2031-06-15" ~coupon_rate:0.05
             ~coupon_frequency:1 ~par_value:100.0 ()) );
      ( "BOND-COUPON",
        instrument "BOND-COUPON" Refdata.Gov_bond "EUR"
          (bond_terms ~maturity:"2031-09-22" ~coupon_rate:0.04
             ~coupon_frequency:1 ~par_value:100.0 ()) );
      ( "BOND-ZERO",
        instrument "BOND-ZERO" Refdata.Gov_bond "EUR"
          (bond_terms ~maturity:"2031-06-15" ~coupon_rate:0.0
             ~coupon_frequency:1 ~par_value:100.0 ()) );
      ( "BOND-SHORT",
        instrument "BOND-SHORT" Refdata.Gov_bond "EUR"
          (bond_terms ~maturity:"2033-06-15" ~coupon_rate:0.03
             ~coupon_frequency:1 ~par_value:100.0 ()) );
      ( "BOND-USD",
        instrument "BOND-USD" Refdata.Gov_bond "USD"
          (bond_terms ~maturity:"2031-06-15" ~coupon_rate:0.06
             ~coupon_frequency:1 ~par_value:100.0 ~country:"US" ~issuer:"US" ())
      );
    ]
  in
  let holdings =
    [
      holding "EQ-EUR" "1";
      holding "BOND-MID" "3";
      holding "BOND-COUPON" "2";
      holding "BOND-ZERO" "5";
      holding "BOND-SHORT" "-2";
      holding "BOND-USD" "4";
    ]
  in
  mk_book instruments holdings

let test_clean_accrued_exposures () =
  let book, state, _factors, pricer = sample_book () in
  let e = Pricing.exposures pricer in
  let base_fx = List.assoc "EUR" state.Market.fx in
  List.iter
    (fun (b : Pricing.bond_spec) ->
      let label = Printf.sprintf "bond-%d" b.pos in
      let fx_ccy = List.assoc b.currency state.Market.fx in
      let scale = b.face *. fx_ccy /. base_fx in
      let dirty_pos = e.Pricing.market_value.(b.pos) in
      let clean_pos = e.Pricing.clean_value.(b.pos) in
      let accrued_pos = e.Pricing.accrued.(b.pos) in
      check_abs
        (label ^ "-pos-clean-plus-accrued")
        dirty_pos (clean_pos +. accrued_pos) 1e-12;
      check_abs
        (label ^ "-accrued-position-formula")
        (b.accrued_per_unit *. b.face *. fx_ccy /. base_fx)
        accrued_pos 1e-12;
      let dirty_unit = dirty_pos /. scale in
      let clean_unit = clean_pos /. scale in
      let accrued_unit = accrued_pos /. scale in
      check_abs (label ^ "-unit-accrued") b.accrued_per_unit accrued_unit 1e-12;
      check_abs
        (label ^ "-unit-clean-plus-accrued")
        dirty_unit
        (clean_unit +. accrued_unit)
        1e-12;
      let target =
        e.Pricing.market_value.(b.pos) *. base_fx /. (b.face *. fx_ccy)
      in
      let y_act = Pricing.bond_ytm b.times b.cashflows b.freq target in
      check_exact (label ^ "-ytm-default-act365") y_act e.Pricing.ytm.(b.pos);
      let y_explicit =
        Pricing.bond_ytm ~convention:Pricing.Act_365 b.times b.cashflows b.freq
          target
      in
      check_exact (label ^ "-ytm-explicit-act365") y_act y_explicit;
      if not (Float.is_finite e.Pricing.ytm_act_act_icma.(b.pos)) then
        Alcotest.failf "%s: ytm_act_act_icma is not finite" label)
    book.Pricing.bonds;
  let coupon_bond = find_bond book "BOND-COUPON" in
  check_abs "coupon-bond-accrued-zero" 0. e.Pricing.accrued.(coupon_bond.pos) 0.;
  check_abs "coupon-bond-clean-eq-dirty"
    e.Pricing.market_value.(coupon_bond.pos)
    e.Pricing.clean_value.(coupon_bond.pos)
    1e-12;
  let zero_bond = find_bond book "BOND-ZERO" in
  check_abs "zero-bond-accrued-zero" 0. e.Pricing.accrued.(zero_bond.pos) 0.;
  check_abs "zero-bond-clean-eq-dirty"
    e.Pricing.market_value.(zero_bond.pos)
    e.Pricing.clean_value.(zero_bond.pos)
    1e-12;
  let short_bond = find_bond book "BOND-SHORT" in
  if not (e.Pricing.market_value.(short_bond.pos) < 0.) then
    Alcotest.fail "short bond market value should be negative";
  if not (e.Pricing.accrued.(short_bond.pos) < 0.) then
    Alcotest.fail "short bond accrued should be negative";
  if
    not
      (e.Pricing.clean_value.(short_bond.pos)
      > e.Pricing.market_value.(short_bond.pos))
  then
    Alcotest.fail "short bond clean value should exceed dirty (less negative)";
  let mid_bond = find_bond book "BOND-MID" in
  if not (e.Pricing.accrued.(mid_bond.pos) > 0.) then
    Alcotest.fail "mid-period bond should have positive accrued";
  let eq = find_position book "EQ-EUR" in
  if not (Float.is_nan e.Pricing.clean_value.(eq.index)) then
    Alcotest.fail "non-bond clean_value should be NaN";
  if not (Float.is_nan e.Pricing.accrued.(eq.index)) then
    Alcotest.fail "non-bond accrued should be NaN"

let test_exposure_rows () =
  let book, _state, _factors, pricer = sample_book () in
  let e = Pricing.exposures pricer in
  let rows = Run.exposure_rows pricer book in
  let base = book.Pricing.base_currency in
  let find_row iid measure =
    List.find_opt
      (fun (r : Run.result_row) ->
        r.dimension = Some "position" && r.key = Some iid && r.measure = measure)
      rows
  in
  let require_row iid measure =
    match find_row iid measure with
    | Some r -> r
    | None -> Alcotest.failf "exposure_rows missing %s for %s" measure iid
  in
  List.iter
    (fun (p : Pricing.position_info) ->
      let iid = p.instrument_id in
      let is_bond =
        p.inst_type = Refdata.Gov_bond || p.inst_type = Refdata.Corp_bond
      in
      if is_bond then (
        let mv_row = require_row iid "market_value" in
        let clean_row = require_row iid "clean_value" in
        let accrued_row = require_row iid "accrued" in
        check_exact ("row-clean-" ^ iid)
          e.Pricing.clean_value.(p.index)
          clean_row.value;
        check_exact ("row-accrued-" ^ iid)
          e.Pricing.accrued.(p.index)
          accrued_row.value;
        if clean_row.value_currency <> Some base then
          Alcotest.failf "%s clean_value value_currency should be base" iid;
        if accrued_row.value_currency <> Some base then
          Alcotest.failf "%s accrued value_currency should be base" iid;
        if clean_row.slice <> mv_row.slice then
          Alcotest.failf "%s clean_value slice differs from market_value" iid;
        if accrued_row.slice <> mv_row.slice then
          Alcotest.failf "%s accrued slice differs from market_value" iid)
      else (
        if find_row iid "clean_value" <> None then
          Alcotest.failf "%s should not emit clean_value" iid;
        if find_row iid "accrued" <> None then
          Alcotest.failf "%s should not emit accrued" iid))
    book.Pricing.positions;
  let coupon_row = require_row "BOND-COUPON" "accrued" in
  check_abs "row-coupon-accrued-zero" 0. coupon_row.value 0.

let test_ytm_convention_registry () =
  if Pricing.default_ytm_convention <> Pricing.Act_365 then
    Alcotest.fail "default YTM convention should be Act_365";
  List.iter
    (fun alias ->
      if Pricing.ytm_convention_of_string alias <> Pricing.Act_365 then
        Alcotest.failf "alias %s should parse as Act_365" alias)
    [ "ACT/365"; "Act/365"; "act_365"; "actual/365" ];
  List.iter
    (fun alias ->
      if Pricing.ytm_convention_of_string alias <> Pricing.Act_act_icma then
        Alcotest.failf "alias %s should parse as Act_act_icma" alias)
    [ "ACT/ACT ICMA"; "Act/Act ICMA"; "act_act_icma"; "ACT/ACT-ICMA" ];
  if Pricing.string_of_ytm_convention Pricing.Act_365 <> "ACT/365" then
    Alcotest.fail "bad canonical Act_365 name";
  if Pricing.string_of_ytm_convention Pricing.Act_act_icma <> "ACT/ACT ICMA"
  then Alcotest.fail "bad canonical Act_act_icma name";
  match Pricing.ytm_convention_of_string "30/360" with
  | _ -> Alcotest.fail "unknown YTM convention should raise Invalid_argument"
  | exception Invalid_argument _ -> ()

let () =
  Alcotest.run "ris-20b"
    [
      ( "ris-20b",
        [
          Alcotest.test_case "accrued-linear-and-coupon-date" `Quick
            test_accrued_linear_and_coupon_date;
          Alcotest.test_case "treasury-icma" `Quick test_treasury_icma;
          Alcotest.test_case "mid-period-icma" `Quick test_mid_period_icma;
          Alcotest.test_case "clean-accrued-exposures" `Quick
            test_clean_accrued_exposures;
          Alcotest.test_case "exposure-rows" `Quick test_exposure_rows;
          Alcotest.test_case "ytm-convention-registry" `Quick
            test_ytm_convention_registry;
        ] );
    ]

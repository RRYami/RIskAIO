(** RIS-19 tests: one Act/365 calendar-time basis (D8) for options, futures and
    the SSVI surface lookup, with horizon ageing in TARGET2 business days.
    Fixture checks skip gracefully when mini-v1 is unavailable. *)

open Risk_core
open Risk_engine

let as_of = Calendar.of_string "2026-09-22"
let expiry_date = Calendar.of_string "2027-06-18"
let future_expiry = Calendar.of_string "2026-12-18"
let money s = Money.decimal_of_string s

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let check_float ~tol name expected actual =
  let diff = abs_float (actual -. expected) in
  if not (diff <= tol) then
    Alcotest.failf "%s: expected %.17g, got %.17g (diff %.3g, tol %.3g)" name
      expected actual diff tol

let check_rel name expected actual tol =
  let diff = abs_float (actual -. expected) in
  let scale = Float.max (abs_float expected) 1e-12 in
  if not (diff <= tol *. scale) then
    Alcotest.failf "%s: expected %.17g, got %.17g (rel %.3e, tol %.3e)" name
      expected actual (diff /. scale) tol

let curve_grid curve_id base =
  List.map
    (fun (tenor, tenor_years) ->
      {
        Marketdata.date = as_of;
        curve_id;
        tenor;
        tenor_years;
        zero_rate = base;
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
      ];
    curves = curve_grid "GOV:EA_AAA:EUR" 0.02;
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

let option_terms ?(call_put = "CALL") ?(style = "EUROPEAN")
    ?(expiry = "2027-06-18") ?(underlying = "EQ-EUR") ?(multiplier = 100.) () =
  [
    ("underlying_instrument_id", `String underlying);
    ("strike", `Float 100.0);
    ("expiry", `String expiry);
    ("call_put", `String call_put);
    ("style", `String style);
    ("multiplier", `Float multiplier);
  ]

let future_terms ?(underlying = "EQ-EUR") ?(expiry = "2026-12-18")
    ?(multiplier = 1.) () =
  [
    ("underlying_instrument_id", `String underlying);
    ("multiplier", `Float multiplier);
    ("expiry", `String expiry);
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

let euro_book () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "OPT-CALL",
        instrument "OPT-CALL" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"CALL" ()) );
      ( "OPT-PUT",
        instrument "OPT-PUT" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"PUT" ()) );
    ]
  in
  mk_book instruments [ holding "OPT-CALL" "1"; holding "OPT-PUT" "1" ]

let find_option book ~call =
  match
    List.find_opt
      (fun (o : Pricing.option_spec) -> o.call = call)
      book.Pricing.options
  with
  | Some o -> o
  | None -> Alcotest.failf "missing option call=%b" call

let norm_cdf x = 0.5 *. Float.erfc (-.x /. sqrt 2.)

let bs_call ~s ~k ~t ~r ~q ~sigma =
  let sq = sqrt t in
  let d1 =
    (Float.log (s /. k) +. ((r -. q +. (0.5 *. sigma *. sigma)) *. t))
    /. (sigma *. sq)
  in
  let d2 = d1 -. (sigma *. sq) in
  (s *. exp (-.q *. t) *. norm_cdf d1) -. (k *. exp (-.r *. t) *. norm_cdf d2)

let bs_put ~s ~k ~t ~r ~q ~sigma =
  let sq = sqrt t in
  let d1 =
    (Float.log (s /. k) +. ((r -. q +. (0.5 *. sigma *. sigma)) *. t))
    /. (sigma *. sq)
  in
  let d2 = d1 -. (sigma *. sq) in
  (k *. exp (-.r *. t) *. norm_cdf (-.d2))
  -. (s *. exp (-.q *. t) *. norm_cdf (-.d1))

let test_day_count () =
  if Day_count.default_convention <> Day_count.Act_365 then
    Alcotest.fail "default day-count convention must be Act_365";
  let expected = 269. /. 365. in
  let yf = Day_count.year_fraction as_of expiry_date in
  check_float ~tol:1e-15 "act365-269" expected yf;
  check_float ~tol:1e-15 "act365-reversed" (-.expected)
    (Day_count.year_fraction expiry_date as_of);
  List.iter
    (fun alias ->
      if Day_count.convention_of_string alias <> Day_count.Act_365 then
        Alcotest.failf "alias %S did not map to Act_365" alias)
    [ "ACT/365"; "Act/365"; "act_365"; "actual/365" ];
  Alcotest.check Alcotest.string "canonical-name" "ACT/365"
    (Day_count.string_of_convention Day_count.Act_365);
  try
    ignore (Day_count.convention_of_string "30/360");
    Alcotest.fail "unknown day-count string was accepted"
  with Invalid_argument msg ->
    if not (contains msg "accepted names" && contains msg "ACT/365") then
      Alcotest.failf "unknown convention error is not clear: %s" msg

let fixture_dir () =
  let candidate =
    match Sys.getenv_opt "RISK_AI_FIXTURES" with
    | Some d -> Some d
    | None ->
        let d = Filename.concat "fixtures" "mini-v1" in
        Some d
  in
  match candidate with
  | Some d when Sys.file_exists (Filename.concat d "marketdata.json") -> Some d
  | _ -> None

let test_mini_fixture () =
  match fixture_dir () with
  | None -> Alcotest.skip ()
  | Some dir ->
      let open Yojson.Basic.Util in
      let manifest =
        Yojson.Basic.from_file (Filename.concat dir "manifest.json")
      in
      let as_of =
        manifest |> member "as_of" |> to_string |> Calendar.of_string
      in
      let instruments =
        Refdata.instruments_of_file (Filename.concat dir "instruments.json")
      in
      let holdings =
        Holdings.holdings_of_file (Filename.concat dir "holdings.json")
      in
      let bundle =
        Marketdata.bundle_of_file (Filename.concat dir "marketdata.json")
      in
      let state = Market.market_state bundle as_of in
      let book = Pricing.build_book holdings instruments state "EUR" None in
      let option =
        match book.Pricing.options with
        | [ (o : Pricing.option_spec) ] -> o
        | _ -> Alcotest.fail "expected one mini-v1 option"
      in
      let future =
        match book.Pricing.futures with
        | [ (f : Pricing.future_spec) ] -> f
        | _ -> Alcotest.fail "expected one mini-v1 future"
      in
      let opt_expiry = Calendar.of_string "2027-06-18" in
      let fut_expiry = Calendar.of_string "2026-12-18" in
      Alcotest.check Alcotest.bool "option-expiry" true
        (Calendar.equal option.Pricing.expiry opt_expiry);
      Alcotest.check Alcotest.bool "future-expiry" true
        (Calendar.equal future.Pricing.expiry fut_expiry);
      check_float ~tol:1e-15 "mini-option-h0" (269. /. 365.)
        (Pricing.time_to_expiry ~as_of ~expiry:option.Pricing.expiry 0);
      let aged = Calendar.add_business_days as_of 10 in
      let expected_h10 =
        float_of_int (Calendar.to_ordinal opt_expiry - Calendar.to_ordinal aged)
        /. 365.
      in
      check_float ~tol:1e-15 "mini-option-h10" expected_h10
        (Pricing.time_to_expiry ~as_of ~expiry:option.Pricing.expiry 10);
      check_float ~tol:1e-15 "mini-option-h10-255" (255. /. 365.)
        (Pricing.time_to_expiry ~as_of ~expiry:option.Pricing.expiry 10);
      check_float ~tol:1e-15 "mini-future-h0" (87. /. 365.)
        (Pricing.time_to_expiry ~as_of ~expiry:future.Pricing.expiry 0)

let test_european_bs_reference () =
  let book, _state, _factors, pricer = euro_book () in
  let v = Pricing.base_values pricer in
  let call = find_option book ~call:true in
  let put = find_option book ~call:false in
  let t = Day_count.year_fraction as_of expiry_date in
  let r = 0.02 and q = 0.01 and sigma = 0.25 and s = 100. and k = 100. in
  let expected_call = 100. *. bs_call ~s ~k ~t ~r ~q ~sigma in
  let expected_put = 100. *. bs_put ~s ~k ~t ~r ~q ~sigma in
  check_rel "european-call-bs-act365" expected_call v.(call.Pricing.pos) 1e-10;
  check_rel "european-put-bs-act365" expected_put v.(put.Pricing.pos) 1e-10;
  let old_t =
    float_of_int (Calendar.business_days_between as_of expiry_date) /. 252.
  in
  let old_call = 100. *. bs_call ~s ~k ~t:old_t ~r ~q ~sigma in
  if
    Float.abs (v.(call.Pricing.pos) -. old_call)
    <= 1e-4 *. Float.max 1. (Float.abs old_call)
  then
    Alcotest.failf "engine call %.12g still matches old bd/252 %.12g"
      v.(call.Pricing.pos) old_call

let test_put_call_parity () =
  let book, _state, _factors, pricer = euro_book () in
  let v = Pricing.base_values pricer in
  let call = find_option book ~call:true in
  let put = find_option book ~call:false in
  let t = Day_count.year_fraction as_of expiry_date in
  let s = 100. and k = 100. and r = 0.02 and q = 0.01 in
  let lhs = v.(call.Pricing.pos) -. v.(put.Pricing.pos) in
  let rhs = 100. *. ((s *. exp (-.q *. t)) -. (k *. exp (-.r *. t))) in
  check_float ~tol:1e-10 "put-call-parity-act365" rhs lhs

let test_boundary () =
  let rec find_eq h =
    if Calendar.compare (Calendar.add_business_days as_of h) expiry_date >= 0
    then h
    else find_eq (h + 1)
  in
  let h_eq = find_eq 0 in
  check_float ~tol:0. "aged-on-expiry" 0.
    (Pricing.time_to_expiry ~as_of ~expiry:expiry_date h_eq);
  check_float ~tol:0. "aged-past-expiry" 0.
    (Pricing.time_to_expiry ~as_of ~expiry:expiry_date (h_eq + 10));
  for h = 0 to h_eq + 30 do
    let t = Pricing.time_to_expiry ~as_of ~expiry:expiry_date h in
    if not (t >= 0.) then Alcotest.failf "negative t=%g at h=%d" t h
  done

let test_futures_act365 () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "FUT-EUR",
        instrument "FUT-EUR" Refdata.Future "EUR"
          (future_terms ~expiry:"2026-12-18" ()) );
    ]
  in
  let book, state, factors, pricer =
    mk_book instruments [ holding "FUT-EUR" "2" ]
  in
  let f =
    match book.Pricing.futures with
    | [ f ] -> f
    | _ -> Alcotest.fail "expected one future"
  in
  let curve_row = Pricing.find_curve_grid state f.Pricing.discount_curve in
  let zero = Array.make (Market.size factors) 0. in
  let r = 0.02 and q = 0.01 and s = 100. in
  List.iter
    (fun h ->
      let t = Pricing.time_to_expiry ~as_of ~expiry:future_expiry h in
      let expected = s *. exp ((r -. q) *. t) in
      let got = Pricing.future_price state factors f zero curve_row h in
      check_rel (Printf.sprintf "future-price-h%d" h) expected got 1e-12;
      check_float ~tol:1e-15
        (Printf.sprintf "future-time-h%d" h)
        t
        (Pricing.future_time pricer f h))
    [ 0; 10 ];
  let t0 = Pricing.time_to_expiry ~as_of ~expiry:future_expiry 0 in
  let expected_f0 = s *. exp ((r -. q) *. t0) in
  check_rel "future-f0-act365" expected_f0 pricer.Pricing.fut_f0.(0) 1e-12;
  let old_t =
    float_of_int (Calendar.business_days_between as_of future_expiry) /. 252.
  in
  let old_f0 = s *. exp ((r -. q) *. old_t) in
  if
    Float.abs (pricer.Pricing.fut_f0.(0) -. old_f0)
    <= 1e-4 *. Float.max 1. (Float.abs old_f0)
  then
    Alcotest.failf "future price %.12g still matches old bd/252 %.12g"
      pricer.Pricing.fut_f0.(0) old_f0

let test_ssvi_t_parity () =
  let instruments =
    [
      ("EQ-EUR", eq_inst);
      ( "OPT-CALL",
        instrument "OPT-CALL" Refdata.Listed_option "EUR"
          (option_terms ~call_put:"CALL" ()) );
    ]
  in
  let book, _state, factors, pricer =
    mk_book instruments [ holding "OPT-CALL" "1" ]
  in
  let o =
    match book.Pricing.options with
    | [ o ] -> o
    | _ -> Alcotest.fail "expected one option"
  in
  let expiries = [| 0.25; 0.5; 1.0 |] in
  let theta = Array.map (fun t -> 0.04 *. t) expiries in
  let surface = { Ssvi.expiries; theta; rho = -0.3; eta = 0.8; gamma = 0.4 } in
  let u = Ssvi.encode surface in
  let decoded = Ssvi.decode expiries u in
  let lat : Pca_latent.latent_set =
    {
      Pca_latent.expiries;
      dates = [| "2026-09-22" |];
      u_hist = [| u |];
      d_hist = [||];
      d_dates = [||];
      n_gap_dropped = 0;
    }
  in
  let env : Run.vol_env = { Run.lat = [ ("EQ-EUR", lat) ]; pc = [] } in
  let states = [ ("EQ-EUR", [| u |]) ] in
  let shocks = [| Array.make (Market.size factors) 0. |] in
  List.iter
    (fun h ->
      let t = Pricing.time_to_expiry ~as_of ~expiry:o.Pricing.expiry h in
      let mat, _clamped, _short, _fallback =
        Run.vol_sigmas pricer factors states env shocks ~h ~scale:1.0
      in
      let sigma =
        match mat with
        | Some m -> m.(0).(0)
        | None -> Alcotest.fail "vol_sigmas returned no surface matrix"
      in
      let s = 100. and r = 0.02 and q = 0.01 in
      let fwd = s *. exp ((r -. q) *. t) in
      let k = Float.log (o.Pricing.strike /. fwd) in
      let expected = Ssvi.iv decoded ~k ~t in
      check_float ~tol:1e-12
        (Printf.sprintf "ssvi-sigma-parity-h%d" h)
        expected sigma;
      let old_t =
        float_of_int (Calendar.business_days_between as_of o.Pricing.expiry)
        /. 252.
      in
      let old_fwd = s *. exp ((r -. q) *. old_t) in
      let old_k = Float.log (o.Pricing.strike /. old_fwd) in
      let old_sigma = Ssvi.iv decoded ~k:old_k ~t:old_t in
      if Float.abs (sigma -. old_sigma) <= 1e-6 then
        Alcotest.failf "ssvi sigma %.12g at h=%d still matches old bd/252 %.12g"
          sigma h old_sigma)
    [ 0; 10 ]

let () =
  Alcotest.run "ris-19-time-basis"
    [
      ( "ris-19",
        [
          Alcotest.test_case "day-count" `Quick test_day_count;
          Alcotest.test_case "mini-v1-fixture" `Quick test_mini_fixture;
          Alcotest.test_case "european-bs-reference" `Quick
            test_european_bs_reference;
          Alcotest.test_case "put-call-parity" `Quick test_put_call_parity;
          Alcotest.test_case "boundary" `Quick test_boundary;
          Alcotest.test_case "futures-act365" `Quick test_futures_act365;
          Alcotest.test_case "ssvi-t-parity" `Quick test_ssvi_t_parity;
        ] );
    ]

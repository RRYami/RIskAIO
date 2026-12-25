(** RIS-15 tests: SSVI short-end flat-theta extrapolation and the
    [vol_short_extrap_options] diagnostic. No fixtures required. *)

open Risk_core
open Risk_engine

let assert_close ~tol name expected actual =
  if not (abs_float (actual -. expected) <= tol) then
    Alcotest.failf "%s: expected %.17g, got %.17g (tol %.3g)" name expected
      actual tol

let flat_surface () =
  let expiries = [| 1. /. 12.; 0.25; 0.5; 1.0 |] in
  let theta = Array.map (fun t -> 0.04 *. t) expiries in
  { Ssvi.expiries; theta; rho = -0.3; eta = 0.8; gamma = 0.4 }

(* --- a. flat 20% ATM smile below the first knot --- *)

let test_flat_short_end () =
  let s = flat_surface () in
  List.iter
    (fun t ->
      let v = Ssvi.iv s ~k:0. ~t in
      assert_close ~tol:1e-6 (Printf.sprintf "atm-iv t=%g" t) 0.20 v)
    [ 5. /. 252.; 10. /. 252. ];
  let ks = [| -0.4; -0.2; -0.05; 0.05; 0.2; 0.4 |] in
  List.iter
    (fun t ->
      Array.iter
        (fun k ->
          let v = Ssvi.iv s ~k ~t in
          Alcotest.check Alcotest.bool
            (Printf.sprintf "finite-pos k=%g t=%g" k t)
            true
            (Float.is_finite v && v > 0.))
        ks)
    [ 5. /. 252.; 10. /. 252. ]

(* --- b. theta_at continuity/monotonicity and non-positive expiry guard --- *)

let test_theta_continuity () =
  let s = flat_surface () in
  let t1 = s.Ssvi.expiries.(0) in
  let below = Ssvi.theta_at s (t1 -. 1e-12) in
  let at = Ssvi.theta_at s t1 in
  assert_close ~tol:1e-12 "continuity-at-T1" at below;
  let prev = ref 0. in
  for i = 1 to 1000 do
    let t = t1 *. float_of_int i /. 1000. in
    let th = Ssvi.theta_at s t in
    Alcotest.check Alcotest.bool
      (Printf.sprintf "monotone i=%d" i)
      true (th >= !prev);
    prev := th
  done;
  List.iter
    (fun t ->
      Alcotest.check (Alcotest.float 0.)
        (Printf.sprintf "nonpos t=%g" t)
        s.Ssvi.theta.(0) (Ssvi.theta_at s t))
    [ 0.; -1e-9; -1. ];
  List.iter
    (fun t ->
      Alcotest.check_raises (Printf.sprintf "iv-nonpos t=%g" t)
        (Ssvi.Ssvi_error "expiry must be positive") (fun () ->
          ignore (Ssvi.iv s ~k:0. ~t)))
    [ 0.; -0.1 ]

(* --- c. at and above T1: bit-identical to the old piecewise-linear rule --- *)

let ref_theta_at s t =
  let m = Array.length s.Ssvi.expiries in
  if t <= s.Ssvi.expiries.(0) then s.Ssvi.theta.(0)
  else if t >= s.Ssvi.expiries.(m - 1) then s.Ssvi.theta.(m - 1)
  else
    let j = ref 0 in
    while !j + 1 < m && s.Ssvi.expiries.(!j + 1) < t do
      incr j
    done;
    let t0 = s.Ssvi.expiries.(!j) and t1 = s.Ssvi.expiries.(!j + 1) in
    let w = (t -. t0) /. (t1 -. t0) in
    s.Ssvi.theta.(!j) +. (w *. (s.Ssvi.theta.(!j + 1) -. s.Ssvi.theta.(!j)))

let ref_iv s ~k ~t =
  let th = ref_theta_at s t in
  let phi = Ssvi.phi_of ~theta:th ~eta:s.Ssvi.eta ~gamma:s.Ssvi.gamma in
  let w = Ssvi.w_of ~k ~theta:th ~rho:s.Ssvi.rho ~phi in
  sqrt (w /. t)

let test_at_and_above_t1_unchanged () =
  let expiries = [| 1. /. 12.; 0.25; 0.5; 1.0 |] in
  let theta = [| 0.02; 0.035; 0.055; 0.09 |] in
  let s = { Ssvi.expiries; theta; rho = -0.3; eta = 0.8; gamma = 0.4 } in
  let ts =
    [
      1. /. 12.;
      (1. /. 12.) +. 0.01;
      0.15;
      0.25;
      0.3;
      0.375;
      0.5;
      0.75;
      1.0;
      1.5;
      2.0;
      10.0;
    ]
  in
  let ks = [| -0.3; 0.; 0.3 |] in
  List.iter
    (fun t ->
      Alcotest.check Alcotest.bool
        (Printf.sprintf "theta-exact t=%g" t)
        true
        (Ssvi.theta_at s t = ref_theta_at s t);
      Array.iter
        (fun k ->
          Alcotest.check Alcotest.bool
            (Printf.sprintf "iv-exact k=%g t=%g" k t)
            true
            (Ssvi.iv s ~k ~t = ref_iv s ~k ~t))
        ks)
    ts

(* --- d. surface constraints on a grid including short extrapolated expiries --- *)

let test_short_end_surface_constraints () =
  let s = flat_surface () in
  let expiries = [| 5. /. 252.; 10. /. 252.; 1. /. 12.; 0.25; 0.5; 1.0 |] in
  let k = [| -1.0; -0.5; -0.25; -0.1; 0.; 0.1; 0.25; 0.5; 1.0 |] in
  let iv =
    Array.map (fun t -> Array.map (fun kk -> Ssvi.iv s ~k:kk ~t) k) expiries
  in
  let rep =
    Surface_constraints.validate_grid ~expiries ~k ~iv ~spot:100. ~rate:0.02
      ~div:0.0
  in
  Alcotest.check Alcotest.bool "valid" true rep.Surface_constraints.valid;
  let gj = Surface_constraints.gj_ok s in
  Alcotest.check Alcotest.string "gj-name" "gj-sufficient"
    gj.Surface_constraints.name;
  Alcotest.check Alcotest.bool "gj-pass" true
    (gj.Surface_constraints.status = Surface_constraints.Pass)

(* --- e. diagnostic: vol_short_extrap_options --- *)

let cal_exp = [| 0.25; 0.5; 1.0 |]
let cal_k = [| -0.75; -0.25; 0.0; 0.25; 0.75 |]
let cal_true_u = [| -2.9; -2.7; -2.55; -0.42; 0.0; 0.41 |]

let gauss st =
  let u1 = Float.max (Random.State.float st 1.0) 1e-300 in
  let u2 = Random.State.float st 1.0 in
  sqrt (-2. *. Float.log u1) *. Float.cos (2. *. Float.pi *. u2)

let synth_grids ~seed u noise =
  let st = Random.State.make [| seed |] in
  let s = Ssvi.decode cal_exp u in
  List.map
    (fun t ->
      let k = Array.copy cal_k
      and iv =
        Array.map (fun kk -> Ssvi.iv s ~k:kk ~t +. (gauss st *. noise)) cal_k
      and w = Array.make (Array.length cal_k) 1. in
      { Quotes.t; k; iv; w })
    (Array.to_list cal_exp)

let e2e_bundle ~n_days ~seed =
  let st = Random.State.make [| seed |] in
  let t0 = Calendar.of_string "2024-08-21" in
  let dates =
    Array.init n_days (fun i ->
        Calendar.to_string (Calendar.add_business_days t0 i))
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
  let open Marketdata in
  let prices =
    Array.to_list
      (Array.mapi
         (fun i c ->
           {
             instrument_id = "EQ1";
             date = Calendar.of_string dates.(i);
             close = Money.decimal_of_string (Printf.sprintf "%.6f" c);
             currency = "EUR";
           })
         closes)
  in
  let fx =
    List.map
      (fun d ->
        {
          date = Calendar.of_string d;
          currency = "EUR";
          rate_to_eur = Money.decimal_of_string "1.0";
        })
      (Array.to_list dates)
  in
  let curves =
    List.concat_map
      (fun d ->
        List.map
          (fun (tenor, yrs) ->
            {
              date = Calendar.of_string d;
              curve_id = "SWAP:EUR";
              tenor;
              tenor_years = yrs;
              zero_rate = 0.02;
            })
          Marketdata.tenors)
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

let e2e_inputs ?(expiry = "2025-02-20") (bundle : Marketdata.bundle) fits =
  let n_days = List.length bundle.Marketdata.prices in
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
          ("expiry", `String expiry);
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
    Calendar.add_business_days (Calendar.of_string "2024-08-21") (n_days - 1)
  in
  ( {
      Run.holdings;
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
      match Ssvi_calibration.fit_day grids ~date:d with
      | Ssvi_calibration.Ok f -> f
      | Ssvi_calibration.Failed x ->
          Alcotest.fail ("e2e fit failed: " ^ x.reason))
    dates

let e2e_config vol =
  let c = Config.default in
  {
    c with
    Config.method_ = Config.Historical;
    confidences = [ 0.99 ];
    horizons = [ 1 ];
    history_days = 30;
    n_scenarios = 1000;
    vol_model = vol;
    vol_pcs = 0;
    vol_universe = (match vol with Config.Frozen -> [] | _ -> [ "EQ1" ]);
  }

let test_vol_short_extrap_diagnostic () =
  let n_days = 41 in
  let bundle = e2e_bundle ~n_days ~seed:99 in
  let dates =
    List.init n_days (fun i ->
        Calendar.to_string
          (Calendar.add_business_days (Calendar.of_string "2024-08-21") i))
  in
  let fits = e2e_fits (List.filteri (fun i _ -> i < 30) dates) in
  let long_inputs, as_of = e2e_inputs bundle fits in
  let short_expiry = Calendar.to_string (Calendar.add_business_days as_of 10) in
  let short_inputs, _ = e2e_inputs ~expiry:short_expiry bundle fits in
  let short_res =
    Run.run_engine short_inputs (e2e_config Config.Bootstrap) ()
  in
  let short_diag = short_res.Run.diagnostics in
  (match List.assoc_opt "vol_short_extrap_options" short_diag with
  | Some (`Int n) ->
      Alcotest.check Alcotest.bool "short-count-positive" true (n > 0)
  | _ -> Alcotest.fail "vol_short_extrap_options missing or not an Int");
  Alcotest.check Alcotest.bool "short-clamped-present" true
    (List.mem_assoc "vol_clamped_options" short_diag);
  let long_res = Run.run_engine long_inputs (e2e_config Config.Bootstrap) () in
  let long_diag = long_res.Run.diagnostics in
  (match List.assoc_opt "vol_short_extrap_options" long_diag with
  | Some (`Int n) -> Alcotest.check Alcotest.int "long-count-zero" 0 n
  | _ -> Alcotest.fail "vol_short_extrap_options missing or not an Int");
  Alcotest.check Alcotest.bool "long-clamped-present" true
    (List.mem_assoc "vol_clamped_options" long_diag)

let () =
  Alcotest.run "risk-ai-ris15"
    [
      ( "ssvi-short-end",
        [
          Alcotest.test_case "flat-20pct" `Quick test_flat_short_end;
          Alcotest.test_case "continuity" `Quick test_theta_continuity;
          Alcotest.test_case "at-above-t1" `Quick test_at_and_above_t1_unchanged;
          Alcotest.test_case "constraints" `Quick
            test_short_end_surface_constraints;
          Alcotest.test_case "diagnostic" `Quick
            test_vol_short_extrap_diagnostic;
        ] );
    ]

(** RIS-16: vol-surface latent states must scale with √h across horizons
    (decision D5-A) while h = 1 stays bit-identical. Covers both historical
    bootstrap and joint Gaussian Monte Carlo. No fixtures required. *)

open Risk_core
open Risk_engine

let mode_name = function
  | Config.Bootstrap -> "bootstrap"
  | Config.Gaussian -> "gaussian"
  | Config.Frozen -> "frozen"

let assert_true name cond = Alcotest.check Alcotest.bool name true cond

let assert_bits name expected actual =
  let n = Array.length expected in
  if n <> Array.length actual then
    Alcotest.failf "%s: length %d vs %d" name n (Array.length actual);
  let bad = ref (-1) in
  for i = 0 to n - 1 do
    if
      !bad < 0
      && Int64.bits_of_float expected.(i) <> Int64.bits_of_float actual.(i)
    then bad := i
  done;
  if !bad >= 0 then
    Alcotest.failf
      "%s: first mismatch at %d: expected %.17g (%Lx), got %.17g (%Lx)" name
      !bad expected.(!bad)
      (Int64.bits_of_float expected.(!bad))
      actual.(!bad)
      (Int64.bits_of_float actual.(!bad))

let assert_state_bits name (expected : (string * float array array) list)
    (actual : (string * float array array) list) =
  if List.length expected <> List.length actual then
    Alcotest.failf "%s: underlying count %d vs %d" name (List.length expected)
      (List.length actual);
  List.iter2
    (fun (ue, ae) (ua, aa) ->
      if ue <> ua then Alcotest.failf "%s: underlying %s vs %s" name ue ua;
      if Array.length ae <> Array.length aa then
        Alcotest.failf "%s/%s: scenario count %d vs %d" name ue
          (Array.length ae) (Array.length aa);
      Array.iteri
        (fun i row ->
          assert_bits (Printf.sprintf "%s/%s[%d]" name ue i) row aa.(i))
        ae)
    expected actual

(* --- synthetic market + varying true latent history --- *)

let cal_exp = [| 0.25; 0.5; 1.0 |]
let cal_k = [| -0.75; -0.25; 0.0; 0.25; 0.75 |]
let cal_true_u = [| -2.9; -2.7; -2.55; -0.42; 0.0; 0.41 |]
let n_days = 121
let history_days = 120
let start_date = "2024-08-21"

let gauss st =
  let u1 = Float.max (Random.State.float st 1.0) 1e-300 in
  let u2 = Random.State.float st 1.0 in
  sqrt (-2. *. Float.log u1) *. Float.cos (2. *. Float.pi *. u2)

let true_us () =
  let st = Random.State.make [| 1601 |] in
  let cur = Array.copy cal_true_u in
  let p = Array.length cur in
  Array.init n_days (fun day ->
      if day > 0 then
        for j = 0 to p - 1 do
          let amp = if j < 3 then 0.06 else 0.03 in
          cur.(j) <-
            cur.(j) +. (amp *. gauss st) -. (0.05 *. (cur.(j) -. cal_true_u.(j)))
        done;
      Array.copy cur)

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
  let t0 = Calendar.of_string start_date in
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
    vols = [ { instrument_id = "EQ1"; atm_vol_30d = 0.4 } ];
    spreads = [];
    dividends = [ { instrument_id = "EQ1"; dividend_yield = 0.01 } ];
  }

let last_close (bundle : Marketdata.bundle) =
  let row = List.nth bundle.prices (List.length bundle.prices - 1) in
  Money.float_of row.close

let e2e_inputs ?expiry (bundle : Marketdata.bundle) fits =
  let as_of =
    Calendar.add_business_days (Calendar.of_string start_date) (n_days - 1)
  in
  let expiry =
    match expiry with
    | Some e -> e
    | None -> Calendar.to_string (Calendar.add_business_days as_of 66)
  in
  let t_exp = Day_count.year_fraction as_of (Calendar.of_string expiry) in
  let strike = last_close bundle *. exp ((0.02 -. 0.01) *. t_exp) in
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
          ("strike", `Float strike);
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
        Holdings.instrument_id = "OPT1";
        quantity = Money.decimal_of_string "100";
        market_value_local = Money.decimal_of_string "0";
        currency = "EUR";
        price = None;
        raw_identifier = "";
        raw_identifier_type = "";
      };
    ]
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
    as_of,
    strike )

let e2e_fits ids =
  let days =
    List.mapi
      (fun i u ->
        let date =
          Calendar.to_string
            (Calendar.add_business_days (Calendar.of_string start_date) i)
        in
        let grids = synth_grids ~seed:(2000 + i) u 0.001 in
        (date, grids))
      ids
  in
  List.map
    (fun out ->
      match out with
      | Ssvi_calibration.Ok f -> f
      | Ssvi_calibration.Failed x ->
          Alcotest.fail ("RIS-16 synthetic fit failed: " ^ x.reason))
    (Ssvi_calibration.fit_history days)

let e2e_config mode =
  let c = Config.default in
  let method_ =
    match mode with
    | Config.Bootstrap -> Config.Historical
    | Config.Gaussian -> Config.Montecarlo
    | Config.Frozen -> Config.Historical
  in
  {
    c with
    Config.method_;
    confidences = [ 0.99 ];
    horizons = [ 1; 10; 20 ];
    history_days;
    weighting = Config.Equal;
    covariance = Config.Sample;
    curve_pcs = 0;
    distribution = Config.Gaussian;
    nu = 5.0;
    n_scenarios = 2000;
    seed = 424242;
    vol_model = mode;
    vol_pcs = 3;
    vol_universe = (match mode with Config.Frozen -> [] | _ -> [ "EQ1" ]);
    stress = [];
    historical_windows = [];
    worst_window_days = 0;
  }

(* --- deterministic shared synthetic data --- *)

type sample = {
  inputs : Run.engine_inputs;
  as_of_s : string;
  last_spot : float;
}

let sample =
  lazy
    (let us = true_us () in
     let fits = e2e_fits (Array.to_list us) in
     let last_fit = List.nth fits (List.length fits - 1) in
     let as_of_s =
       Calendar.add_business_days (Calendar.of_string start_date) (n_days - 1)
     in
     let t_exp =
       Day_count.year_fraction as_of_s
         (Calendar.add_business_days as_of_s 66)
     in
     let base_iv =
       Ssvi.iv
         (Ssvi.decode last_fit.Ssvi_calibration.expiries
            last_fit.Ssvi_calibration.u)
         ~k:0. ~t:t_exp
     in
     let bundle = e2e_bundle ~n_days ~seed:99 in
     let bundle =
       {
         bundle with
         Marketdata.vols =
           [ { Marketdata.instrument_id = "EQ1"; atm_vol_30d = base_iv } ];
       }
     in
     let inputs, as_of, _strike = e2e_inputs bundle fits in
     {
       inputs;
       as_of_s = Calendar.to_string as_of;
       last_spot = last_close bundle;
     })

type case = {
  mode : Config.vol_model;
  sample : sample;
  config : Config.run_config;
  res : Run.engine_result;
  pricer : Pricing.pricer;
  v0 : float array;
  factors : Market.factor_set;
  env : Run.vol_env;
  lat : Pca_latent.latent_set;
  pc : Pca_latent.pca;
  shocks : float array array;
}

let build_case mode =
  let s = Lazy.force sample in
  let config = e2e_config mode in
  let res = Run.run_engine s.inputs config () in
  let state = Market.market_state s.inputs.bundle s.inputs.as_of in
  let book =
    Pricing.build_book s.inputs.holdings s.inputs.instruments state
      s.inputs.base_currency s.inputs.row_portfolios
  in
  let factors =
    Market.build_factors s.inputs.bundle ~equity_ids:(Pricing.equity_ids book)
      ~fx_ccys:(Pricing.currencies book) ~curve_ccys:(Pricing.curve_ids book)
      ~history_days:(Some config.history_days)
  in
  let pricer = Pricing.make_pricer book state factors in
  let v0 = Pricing.base_values pricer in
  let env = Option.get (Run.vol_env_of_inputs s.inputs config) in
  let lat = List.assoc "EQ1" env.Run.lat in
  let pc = List.assoc "EQ1" env.Run.pc in
  let shocks, _weights, _diag, _states =
    Run.one_day_shocks factors config ~vol:(Some env) ~as_of:(Some s.as_of_s) ()
  in
  { mode; sample = s; config; res; pricer; v0; factors; env; lat; pc; shocks }

let bootstrap_case = lazy (build_case Config.Bootstrap)
let gaussian_case = lazy (build_case Config.Gaussian)

(* --- independent state reconstruction (mirrors Pca_latent + joint draws) --- *)

let bootstrap_states_independent case h =
  let scale = sqrt (float_of_int h) in
  let as_of = case.sample.as_of_s in
  let base = Pca_latent.base_state case.lat ~as_of in
  let arr =
    Array.init (Array.length case.factors.return_dates) (fun i ->
        let d = Calendar.to_string case.factors.return_dates.(i) in
        match Pca_latent.diff_of_date case.lat d with
        | None -> Array.copy base
        | Some diff ->
            if h = 1 then Pca_latent.state_of_diff case.lat case.pc ~as_of diff
            else
              let incr = Pca_latent.project case.pc diff in
              Array.init (Array.length base) (fun a ->
                  base.(a) +. (scale *. incr.(a))))
  in
  [ ("EQ1", arr) ]

(* Replicates Run.one_day_shocks's Gaussian joint draw construction for the
   synthetic config (curve_pcs = 0, Sample covariance, Gaussian draws). *)
let gaussian_states_independent case ~scale =
  let as_of = case.sample.as_of_s in
  let env = case.env in
  let in_all d =
    List.for_all
      (fun (_, (lat : Pca_latent.latent_set)) ->
        Pca_latent.diff_of_date lat d <> None)
      env.Run.lat
  in
  let aligned =
    Array.init (Array.length case.factors.history) Fun.id
    |> Array.to_list
    |> List.filter (fun i ->
           in_all (Calendar.to_string case.factors.return_dates.(i)))
  in
  let per_u =
    List.map
      (fun (u, (lat : Pca_latent.latent_set)) ->
        let pc = List.assoc u env.Run.pc in
        let scores =
          List.map
            (fun i ->
              let d =
                Option.get
                  (Pca_latent.diff_of_date lat
                     (Calendar.to_string case.factors.return_dates.(i)))
              in
              Pca_latent.scores pc d)
            aligned
        in
        (u, lat, pc, scores))
      env.Run.lat
  in
  let rd = Market.size case.factors in
  let combined =
    Array.of_list
      (List.mapi
         (fun a i ->
           let row = ref (Array.copy case.factors.history.(i)) in
           List.iter
             (fun (_, _, _, scores) ->
               row := Array.append !row (List.nth scores a))
             per_u;
           !row)
         aligned)
  in
  let fac = Stats.psd_cholesky (Stats.sample_covariance combined) in
  let draws =
    Stats.mc_shocks fac.Stats.chol ~n:case.config.n_scenarios
      ~seed:case.config.seed ~distribution:`Gaussian ~nu:case.config.nu
  in
  let offsets =
    let off = ref rd in
    List.map
      (fun (u, _, (pc : Pca_latent.pca), _) ->
        let o = !off in
        off := !off + pc.Pca_latent.k;
        (u, o))
      per_u
  in
  List.map
    (fun (u, (lat : Pca_latent.latent_set), (pc : Pca_latent.pca), _) ->
      let base = Pca_latent.base_state lat ~as_of in
      let off = List.assoc u offsets in
      let arr =
        Array.init case.config.n_scenarios (fun r ->
            Array.init (Array.length base) (fun a ->
                let s = ref pc.Pca_latent.mean.(a) in
                for j = 0 to pc.Pca_latent.k - 1 do
                  s :=
                    !s +. (pc.Pca_latent.loadings.(a).(j) *. draws.(r).(off + j))
                done;
                base.(a) +. (scale *. !s)))
      in
      (u, arr))
    per_u

let independent_states case h =
  let scale = sqrt (float_of_int h) in
  match case.mode with
  | Config.Bootstrap -> bootstrap_states_independent case h
  | Config.Gaussian -> gaussian_states_independent case ~scale
  | Config.Frozen -> failwith "no vol states for frozen"

let engine_states_for_h case h =
  let scale = sqrt (float_of_int h) in
  let _, _, _, states =
    Run.one_day_shocks case.factors case.config ~vol:(Some case.env)
      ~as_of:(Some case.sample.as_of_s) ~vol_scale:scale ()
  in
  states

let pnl_of res key =
  match List.assoc_opt key res.Run.pnl with
  | Some a -> a
  | None -> Alcotest.fail ("missing pnl row " ^ key)

let expected_pnl case h =
  let states = independent_states case h in
  let scale = sqrt (float_of_int h) in
  let vsigma, _, _, _ =
    Run.vol_sigmas case.pricer case.factors states case.env case.shocks ~h
      ~scale
  in
  Run.total_pnl case.pricer case.v0 case.shocks h case.config.chunk_size None
    scale ~vol_sigma:vsigma ()

let summary_value res ~measure ~h =
  let matches (r : Run.result_row) =
    r.view = "summary" && r.measure = measure
    && (match List.assoc_opt "horizon_days" r.slice with
       | Some (`Int x) -> x = h
       | _ -> false)
    &&
    match List.assoc_opt "confidence" r.slice with
    | Some (`Float a) -> Float.abs (a -. 0.99) < 1e-12
    | _ -> false
  in
  match List.find_opt matches res.Run.rows with
  | Some r -> r.value
  | None -> Alcotest.failf "missing summary %s h=%d" measure h

let summary_std states lat =
  let _, arr = List.hd states in
  let ivs =
    Array.map
      (fun u ->
        let surf = Ssvi.decode lat.Pca_latent.expiries u in
        Ssvi.iv surf ~k:0. ~t:0.25)
      arr
  in
  let n = Array.length ivs in
  let mean = Array.fold_left ( +. ) 0. ivs /. float_of_int n in
  let ss = ref 0. in
  Array.iter (fun v -> ss := !ss +. ((v -. mean) *. (v -. mean))) ivs;
  sqrt (!ss /. float_of_int (n - 1))

let check_state_vs_engine case h =
  let name = mode_name case.mode in
  let expected = independent_states case h in
  let actual = engine_states_for_h case h in
  assert_state_bits (Printf.sprintf "%s h=%d states" name h) expected actual;
  let exp_pnl = expected_pnl case h in
  let eng_pnl = pnl_of case.res ("h" ^ string_of_int h) in
  assert_bits
    (Printf.sprintf "%s h=%d pnl bit-identical" name h)
    exp_pnl eng_pnl

(* --- a. h = 1 bit-identical --- *)
let test_h1_bit_identical () =
  List.iter
    (fun case ->
      check_state_vs_engine case 1;
      (* pre-change path uses one_day_shocks without vol_scale *)
      let _, _, _, st =
        Run.one_day_shocks case.factors case.config ~vol:(Some case.env)
          ~as_of:(Some case.sample.as_of_s) ()
      in
      assert_state_bits
        (Printf.sprintf "%s h=1 default states" (mode_name case.mode))
        (independent_states case 1)
        st)
    [ Lazy.force bootstrap_case; Lazy.force gaussian_case ]

(* --- b. per-horizon scaling exactness --- *)
let test_horizon_scaling () =
  List.iter
    (fun case ->
      let name = mode_name case.mode in
      List.iter
        (fun h ->
          check_state_vs_engine case h;
          let st = independent_states case h in
          let _, arr = List.hd st in
          let base =
            Pca_latent.base_state case.lat ~as_of:case.sample.as_of_s
          in
          let scale = sqrt (float_of_int h) in
          (* State formula check: scaled - base == scale * unscaled increment
             within rounding; bootstrap direct reconstruction is exact. *)
          (if case.mode = Config.Bootstrap then
             let _, arr1 = List.hd (independent_states case 1) in
             Array.iteri
               (fun i row ->
                 let p = Array.length base in
                 for a = 0 to p - 1 do
                   let incr = arr1.(i).(a) -. base.(a) in
                   let expected = base.(a) +. (scale *. incr) in
                   (* exact for direct project; increment reconstruction can be
                     1 ulp off due to rounding, keep tolerance tight *)
                   if
                     Float.abs (row.(a) -. expected)
                     > 1e-12 *. Float.max 1. (abs_float row.(a))
                   then
                     Alcotest.failf "%s h=%d state scaling [%d][%d]" name h i a
                 done)
               arr);
          Printf.printf "[RIS-16] %s h=%d scaling exact (states+pnl)\n%!" name h)
        [ 10; 20 ])
    [ Lazy.force bootstrap_case; Lazy.force gaussian_case ]

(* --- c. scenario IV dispersion --- *)
let test_iv_dispersion () =
  List.iter
    (fun case ->
      let name = mode_name case.mode in
      let sd1 = summary_std (independent_states case 1) case.lat in
      let sd10 = summary_std (independent_states case 10) case.lat in
      let sd20 = summary_std (independent_states case 20) case.lat in
      let r10 = sd10 /. sd1 and r20 = sd20 /. sd1 in
      Printf.printf
        "[RIS-16] %s atm-iv sd: h1=%.6g h10=%.6g h20=%.6g; ratios h10/h1=%.4f \
         h20/h1=%.4f\n\
         %!"
        name sd1 sd10 sd20 r10 r20;
      assert_true
        (name ^ " sd ratios positive")
        (sd1 > 0. && sd10 > 0. && sd20 > 0.);
      assert_true (name ^ " sd10/sd1 in range") (r10 >= 2.6 && r10 <= 3.7);
      assert_true (name ^ " sd20/sd1 in range") (r20 >= 3.6 && r20 <= 5.3);
      assert_true (name ^ " sd20 > sd10") (sd20 > sd10))
    [ Lazy.force bootstrap_case; Lazy.force gaussian_case ]

(* --- d. option-book VaR / ES growth and frozen-vol comparison --- *)
let test_var_es_growth () =
  List.iter
    (fun case ->
      let name = mode_name case.mode in
      let var h = summary_value case.res ~measure:"var" ~h in
      let es h = summary_value case.res ~measure:"es" ~h in
      let v1 = var 1 and v10 = var 10 and v20 = var 20 in
      let e1 = es 1 and e10 = es 10 and e20 = es 20 in
      let rv10 = v10 /. v1 and rv20 = v20 /. v1 in
      let re10 = e10 /. e1 and re20 = e20 /. e1 in
      assert_true (name ^ " var h1 > 0") (v1 > 0.);
      assert_true (name ^ " var10 ratio > 2") (rv10 > 2.0);
      assert_true (name ^ " var20 ratio > var10 ratio") (rv20 > rv10);
      assert_true (name ^ " es10 ratio > 2") (re10 > 2.0);
      assert_true (name ^ " es20 ratio > es10 ratio") (re20 > re10);
      (* frozen-vol comparison: same method/config, vol_model Frozen *)
      let fconfig =
        { case.config with Config.vol_model = Config.Frozen; vol_universe = [] }
      in
      let fres = Run.run_engine case.sample.inputs fconfig () in
      let fv h = summary_value fres ~measure:"var" ~h in
      let fe h = summary_value fres ~measure:"es" ~h in
      let fv1 = fv 1 and fv10 = fv 10 and fv20 = fv 20 in
      let fe1 = fe 1 and fe10 = fe 10 and fe20 = fe 20 in
      let frv10 = fv10 /. fv1 and frv20 = fv20 /. fv1 in
      let fre10 = fe10 /. fe1 and fre20 = fe20 /. fe1 in
      Printf.printf
        "[RIS-16] %s var99: h1=%.6g h10=%.6g h20=%.6g; ratios h10/h1=%.4f \
         h20/h1=%.4f; ES99: h1=%.6g h10=%.6g h20=%.6g; ratios %.4f %.4f\n\
         %!"
        name v1 v10 v20 rv10 rv20 e1 e10 e20 re10 re20;
      Printf.printf
        "[RIS-16] %s frozen var99: h1=%.6g h10=%.6g h20=%.6g ratios %.4f %.4f; \
         ES99 h1=%.6g h10=%.6g h20=%.6g ratios %.4f %.4f\n\
         %!"
        name fv1 fv10 fv20 frv10 frv20 fe1 fe10 fe20 fre10 fre20;
      assert_true
        (name ^ " vol contribution h20 var differs")
        (Float.abs (v20 -. fv20) > 1e-6 *. Float.max 1. (Float.abs fv20));
      assert_true
        (name ^ " vol contribution h20 es differs")
        (Float.abs (e20 -. fe20) > 1e-6 *. Float.max 1. (Float.abs fe20)))
    [ Lazy.force bootstrap_case; Lazy.force gaussian_case ]

(* --- e. bootstrap exact date pairing --- *)
let test_bootstrap_pairing () =
  let case = Lazy.force bootstrap_case in
  let name = mode_name case.mode in
  let as_of = case.sample.as_of_s in
  let base = Pca_latent.base_state case.lat ~as_of in
  let n = Array.length case.factors.return_dates in
  let diff_at i =
    let d = Calendar.to_string case.factors.return_dates.(i) in
    Pca_latent.diff_of_date case.lat d
  in
  List.iter
    (fun h ->
      let scale = sqrt (float_of_int h) in
      let expected =
        Array.init n (fun i ->
            match diff_at i with
            | None -> Array.copy base
            | Some diff ->
                let incr = Pca_latent.project case.pc diff in
                Array.init (Array.length base) (fun a ->
                    base.(a) +. (scale *. incr.(a))))
      in
      let actual =
        match engine_states_for_h case h with
        | [ ("EQ1", arr) ] -> arr
        | _ -> Alcotest.fail "unexpected bootstrap underlying set"
      in
      Array.iteri
        (fun i row ->
          assert_bits
            (Printf.sprintf "%s pairing h=%d scen=%d" name h i)
            expected.(i) row)
        expected;
      (* shuffled pairing (cyclic shift) must differ *)
      let shuffled =
        Array.init n (fun i ->
            match diff_at ((i + 1) mod n) with
            | None -> Array.copy base
            | Some diff ->
                let incr = Pca_latent.project case.pc diff in
                Array.init (Array.length base) (fun a ->
                    base.(a) +. (scale *. incr.(a))))
      in
      let mismatch = ref false in
      Array.iteri
        (fun i row ->
          let same = ref true in
          for a = 0 to Array.length row - 1 do
            if
              Int64.bits_of_float shuffled.(i).(a)
              <> Int64.bits_of_float actual.(i).(a)
            then same := false
          done;
          if not !same then mismatch := true)
        actual;
      assert_true
        (Printf.sprintf "%s h=%d shuffled pairing differs" name h)
        !mismatch;
      Printf.printf "[RIS-16] %s h=%d exact return_date pairing verified\n%!"
        name h)
    [ 10; 20 ];
  (* Missing-date rows fall back exactly to base at any scale. *)
  let n_diff = Array.length case.lat.Pca_latent.d_dates in
  let lat_missing =
    {
      case.lat with
      Pca_latent.d_dates = Array.sub case.lat.Pca_latent.d_dates 1 (n_diff - 1);
      d_hist = Array.sub case.lat.Pca_latent.d_hist 1 (n_diff - 1);
    }
  in
  let env_missing : Run.vol_env =
    { lat = [ ("EQ1", lat_missing) ]; pc = [ ("EQ1", case.pc) ] }
  in
  let scale = sqrt 10. in
  let st, fb =
    Run.vol_states_hist env_missing ~as_of ~scale case.factors.return_dates n
  in
  let arr = List.assoc "EQ1" st in
  let missing_i =
    let rec find i =
      if i >= n then failwith "expected one missing date"
      else
        match
          Pca_latent.diff_of_date lat_missing
            (Calendar.to_string case.factors.return_dates.(i))
        with
        | None -> i
        | Some _ -> find (i + 1)
    in
    find 0
  in
  assert_true "fallback count positive" (fb >= 1);
  assert_bits "fallback row stays at base" base arr.(missing_i)

(* --- f. decoded-surface admissibility at h = 20 + diagnostics --- *)
let test_surface_admissibility () =
  let grid_exp = [| 5. /. 252.; 0.25; 0.5; 1.0 |] in
  let grid_k = [| -0.5; -0.25; 0.0; 0.25; 0.5 |] in
  List.iter
    (fun case ->
      let name = mode_name case.mode in
      let states = independent_states case 20 in
      let _, arr = List.hd states in
      let n = Array.length arr in
      let spot = case.sample.last_spot in
      let all_iv_pos = ref true in
      for r = 0 to n - 1 do
        let surf = Ssvi.decode case.lat.Pca_latent.expiries arr.(r) in
        let iv =
          Array.map
            (fun t ->
              Array.map
                (fun kk ->
                  let v = Ssvi.iv surf ~k:kk ~t in
                  if not (Float.is_finite v && v > 0.) then all_iv_pos := false;
                  v)
                grid_k)
            grid_exp
        in
        let rep =
          Surface_constraints.validate_grid ~expiries:grid_exp ~k:grid_k ~iv
            ~spot ~rate:0.02 ~div:0.01
        in
        let check_status nm =
          match
            List.find_opt
              (fun (c : Surface_constraints.check) -> c.name = nm)
              rep.Surface_constraints.checks
          with
          | Some c -> c.status = Surface_constraints.Pass
          | None -> false
        in
        if
          not
            (rep.Surface_constraints.valid && check_status "calendar"
           && check_status "convexity")
        then Alcotest.failf "%s h=20 scenario %d decoded surface invalid" name r
      done;
      assert_true (name ^ " all h=20 IVs finite positive") !all_iv_pos;
      (* diagnostics present *)
      let has_int key =
        match List.assoc_opt key case.res.Run.diagnostics with
        | Some (`Int v) ->
            assert_true (Printf.sprintf "%s %s non-negative" name key) (v >= 0);
            Some v
        | Some _ -> Alcotest.failf "%s diagnostic %s not Int" name key
        | None -> None
      in
      let fb =
        match has_int "vol_decode_fallback_evals" with
        | Some v -> v
        | None ->
            Alcotest.failf "%s missing diagnostic vol_decode_fallback_evals"
              name
      in
      ignore (has_int "vol_clamped_options");
      ignore (has_int "vol_short_extrap_options");
      (if case.mode = Config.Bootstrap then
         let v =
           match
             List.assoc_opt "vol_fallback_scenarios" case.res.Run.diagnostics
           with
           | Some (`Int v) -> v
           | _ -> Alcotest.fail "bootstrap missing vol_fallback_scenarios"
         in
         assert_true "bootstrap fallback scenarios zero" (v = 0));
      Printf.printf
        "[RIS-16] %s h=20 surfaces valid (%d scenarios), \
         vol_decode_fallback_evals=%d\n\
         %!"
        name n fb)
    [ Lazy.force bootstrap_case; Lazy.force gaussian_case ]

let () =
  Alcotest.run "risk-ai-ris-16"
    [
      ( "vol-horizon",
        [
          Alcotest.test_case "h1-bit-identical" `Quick test_h1_bit_identical;
          Alcotest.test_case "horizon-scaling" `Quick test_horizon_scaling;
          Alcotest.test_case "iv-dispersion" `Quick test_iv_dispersion;
          Alcotest.test_case "var-es-growth" `Quick test_var_es_growth;
          Alcotest.test_case "bootstrap-pairing" `Quick test_bootstrap_pairing;
          Alcotest.test_case "surface-admissibility" `Quick
            test_surface_admissibility;
        ] );
    ]

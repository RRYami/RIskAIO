(** RIS-21a tests: horizon_method config (sqrt_h default, overlapping historical
    h-day sums with scale = 1), weighted band-mean component VaR, metadata, and
    stable default config JSON/hash. No fixtures required. *)

open Risk_core
open Risk_engine

let eps = Alcotest.float 1e-12
let eps9 = Alcotest.float 1e-9
let eps10 = Alcotest.float 1e-10
let money = Money.decimal_of_string

let instrument iid ccy : Refdata.instrument_record =
  {
    Refdata.instrument_id = iid;
    inst_type = Refdata.Equity;
    currency = ccy;
    terms = [];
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

let n_returns = 250

let dates =
  let start = Calendar.of_string "2024-01-02" in
  Array.init (n_returns + 1) (fun i -> Calendar.add_business_days start i)

let ref_return which i =
  match which with
  | 0 ->
      (0.012 *. sin (float_of_int i *. 0.37))
      +. (0.004 *. cos (float_of_int i *. 0.13))
      +. if i mod 29 = 0 then -0.03 else 0.
  | _ ->
      (-0.009 *. sin ((float_of_int i *. 0.23) +. 0.4))
      +. (0.005 *. cos (float_of_int i *. 0.07))
      +. if i mod 31 = 0 then -0.025 else 0.

let price_series which =
  let p = ref (if which = 0 then 100. else 60.) in
  Array.init (n_returns + 1) (fun i ->
      if i > 0 then p := !p *. exp (ref_return which (i - 1));
      money (Printf.sprintf "%.10f" !p))

let prices_a = price_series 0
let prices_b = price_series 1
let last_date = dates.(n_returns)

let bundle : Marketdata.bundle =
  let prices =
    Array.to_list
      (Array.mapi
         (fun i date ->
           {
             Marketdata.instrument_id = "EQ:A";
             date;
             close = prices_a.(i);
             currency = "EUR";
           })
         dates)
    @ Array.to_list
        (Array.mapi
           (fun i date ->
             {
               Marketdata.instrument_id = "EQ:B";
               date;
               close = prices_b.(i);
               currency = "EUR";
             })
           dates)
  in
  let curves =
    List.map
      (fun (tenor, yrs) ->
        {
          Marketdata.date = last_date;
          curve_id = "SWAP:EUR";
          tenor;
          tenor_years = yrs;
          zero_rate = 0.02 +. (0.001 *. yrs);
        })
      Marketdata.tenors
  in
  {
    Marketdata.prices;
    fx =
      [
        {
          Marketdata.date = last_date;
          currency = "EUR";
          rate_to_eur = money "1.0";
        };
      ];
    curves;
    vols = [];
    spreads = [];
    dividends = [];
  }

let inputs : Run.engine_inputs =
  {
    Run.holdings = [ holding "EQ:A" "10"; holding "EQ:B" "7" ];
    instruments =
      [ ("EQ:A", instrument "EQ:A" "EUR"); ("EQ:B", instrument "EQ:B" "EUR") ];
    bundle;
    as_of = last_date;
    base_currency = "EUR";
    row_portfolios = None;
    surf_fits = [];
  }

let base_config ?(horizon_method = Config.Sqrt_h) ?(weighting = Config.Equal)
    ?(horizons = [ 1; 5 ]) () : Config.run_config =
  {
    Config.default with
    history_days = n_returns;
    horizons;
    horizon_method;
    confidences = [ 0.99 ];
    component_confidence = 0.99;
    weighting;
    stress = [];
    historical_windows = [];
    worst_window_days = 0;
    chunk_size = 64;
    method_ = Config.Historical;
  }

let has_key key = function `Assoc l -> List.mem_assoc key l | _ -> false

let assoc_add key value = function
  | `Assoc l -> `Assoc ((key, value) :: List.remove_assoc key l)
  | _ -> failwith "expected assoc"

let assert_bits name expected actual =
  if Array.length expected <> Array.length actual then
    Alcotest.failf "%s: length %d vs %d" name (Array.length expected)
      (Array.length actual);
  Array.iteri
    (fun i e ->
      if Int64.bits_of_float e <> Int64.bits_of_float actual.(i) then
        Alcotest.failf "%s[%d]: %.17g (%Lx) vs %.17g (%Lx)" name i e
          (Int64.bits_of_float e) actual.(i)
          (Int64.bits_of_float actual.(i)))
    expected

let find_summary_var (res : Run.engine_result) ~alpha ~h =
  List.find_map
    (fun (r : Run.result_row) ->
      match
        ( r.view = "summary" && r.measure = "var",
          List.assoc_opt "confidence" r.slice,
          List.assoc_opt "horizon_days" r.slice )
      with
      | true, Some (`Float c), Some (`Int hh)
        when abs_float (c -. alpha) < 1e-15 && hh = h ->
          Some r
      | _ -> None)
    res.rows
  |> function
  | Some r -> r
  | None -> Alcotest.failf "missing summary var alpha=%g h=%d" alpha h

let component_var_rows (res : Run.engine_result) ~dim ~alpha ~h =
  List.filter
    (fun (r : Run.result_row) ->
      r.view = "component" && r.dimension = Some dim && r.measure = "var"
      &&
      match
        ( List.assoc_opt "confidence" r.slice,
          List.assoc_opt "horizon_days" r.slice )
      with
      | Some (`Float c), Some (`Int hh) ->
          abs_float (c -. alpha) < 1e-15 && hh = h
      | _ -> false)
    res.rows

let slice_string (r : Run.result_row) key =
  match List.assoc_opt key r.slice with Some (`String s) -> Some s | _ -> None

(* --- 1. horizon_method parsing + config JSON/hash stability --- *)

let baseline_config_hash = "a8c911f139dc5c0c030cb3ed4f771740"

let test_config_horizon_method () =
  Alcotest.check Alcotest.bool "sqrt parse" true
    (Config.horizon_method_of_string "sqrt_h" = Config.Sqrt_h);
  Alcotest.check Alcotest.bool "overlap parse" true
    (Config.horizon_method_of_string "overlapping" = Config.Overlapping);
  Alcotest.check Alcotest.string "sqrt print" "sqrt_h"
    (Config.horizon_method_to_string Config.Sqrt_h);
  Alcotest.check Alcotest.string "overlap print" "overlapping"
    (Config.horizon_method_to_string Config.Overlapping);
  (match
     try
       ignore (Config.horizon_method_of_string "bogus");
       None
     with Invalid_argument msg -> Some msg
   with
  | Some msg ->
      if not (String.length msg >= 8 && String.sub msg 0 8 = "unknown ") then
        Alcotest.failf "unexpected parse error %S" msg
  | None -> Alcotest.fail "unknown horizon method accepted");
  let c = Config.default in
  Alcotest.check Alcotest.bool "default is sqrt_h" true
    (c.horizon_method = Config.Sqrt_h);
  let j = Config.to_yojson c in
  Alcotest.check Alcotest.bool "default omits horizon_method" false
    (has_key "horizon_method" j);
  let js = Yojson.Basic.to_string j in
  let back = Config.of_yojson j in
  Alcotest.check Alcotest.bool "default json roundtrip method" true
    (back.horizon_method = Config.Sqrt_h);
  Alcotest.check Alcotest.string "default json stable" js
    (Config.to_yojson back |> Yojson.Basic.to_string);
  let explicit_sqrt = { c with horizon_method = Config.Sqrt_h } in
  Alcotest.check Alcotest.string "explicit sqrt_h omits key" js
    (Config.to_yojson explicit_sqrt |> Yojson.Basic.to_string);
  Alcotest.check Alcotest.string "default config hash unchanged"
    baseline_config_hash
    (Digest.to_hex (Digest.string js));
  let ov = { c with horizon_method = Config.Overlapping } in
  let ovj = Config.to_yojson ov in
  (match ovj with
  | `Assoc l ->
      Alcotest.check
        (Alcotest.option Alcotest.string)
        "overlap emitted" (Some "overlapping")
        (match List.assoc_opt "horizon_method" l with
        | Some (`String s) -> Some s
        | _ -> None)
  | _ -> Alcotest.fail "config json not assoc");
  let ov_back = Config.of_yojson ovj in
  Alcotest.check Alcotest.bool "overlap roundtrip" true
    (ov_back.horizon_method = Config.Overlapping);
  Alcotest.check Alcotest.string "overlap json stable"
    (Yojson.Basic.to_string ovj)
    (Config.to_yojson ov_back |> Yojson.Basic.to_string);
  let explicit_sqrt_json = assoc_add "horizon_method" (`String "sqrt_h") j in
  let parsed = Config.of_yojson explicit_sqrt_json in
  Alcotest.check Alcotest.bool "explicit sqrt_h parsed" true
    (parsed.horizon_method = Config.Sqrt_h);
  Alcotest.check Alcotest.string "parsed sqrt_h serializes omitted" js
    (Config.to_yojson parsed |> Yojson.Basic.to_string)

(* --- 2. Stats.component_var: weighted/equal/fallback --- *)

let test_component_var_weighting () =
  let n = 400 in
  let pnl =
    Array.init n (fun i ->
        (0.03 *. sin (float_of_int i *. 0.17))
        +. (0.02 *. cos (float_of_int i *. 0.41))
        -. if i mod 7 = 0 then 0.05 else 0.)
  in
  let weights = Stats.ewma_weights n 0.95 in
  let tail = Stats.var_es pnl ~alpha:0.95 ~weights:(Some weights) in
  let band = Stats.var_band tail n in
  let group = Array.map (fun s -> [| 0.7 *. pnl.(s); 0.3 *. pnl.(s) |]) band in
  let sum a = Array.fold_left ( +. ) 0. a in
  let cvar_eq = Stats.component_var group tail in
  Alcotest.check eps10 "equal sum = var" tail.var (sum cvar_eq);
  let cvar_w = Stats.component_var ~scenario_weights:weights group tail in
  Alcotest.check eps10 "weighted sum = var" tail.var (sum cvar_w);
  (* manual weighted band mean, rescaled to VaR *)
  let bw_sum = Array.fold_left (fun a s -> a +. weights.(s)) 0. band in
  let manual =
    Array.init 2 (fun g ->
        let s = ref 0. in
        Array.iter
          (fun s_idx ->
            s :=
              !s
              +. weights.(s_idx) /. bw_sum
                 *. (-.pnl.(s_idx) *. if g = 0 then 0.7 else 0.3))
          band;
        !s)
  in
  let mt = manual.(0) +. manual.(1) in
  let expected = Array.map (fun c -> c *. (tail.var /. mt)) manual in
  Alcotest.check eps "weighted matches manual band mean" expected.(0) cvar_w.(0);
  Alcotest.check eps "weighted matches manual band mean 1" expected.(1)
    cvar_w.(1);
  let equal_w = Array.make n (1. /. float_of_int n) in
  let cvar_equal_w = Stats.component_var ~scenario_weights:equal_w group tail in
  Alcotest.check eps "equal weights = legacy" cvar_eq.(0) cvar_equal_w.(0);
  let zero_w = Array.make n 0. in
  let cvar_zero = Stats.component_var ~scenario_weights:zero_w group tail in
  Alcotest.check eps "zero weights fallback equal" cvar_eq.(0) cvar_zero.(0)

(* --- 3. overlapping historical windows + scale = 1 + default parity --- *)

let test_overlapping_and_default_parity () =
  let res_default = Run.run_engine inputs (base_config ()) () in
  let res_explicit =
    Run.run_engine inputs (base_config ~horizon_method:Config.Sqrt_h ()) ()
  in
  Alcotest.check Alcotest.string "default/explicit sqrt rows"
    (Yojson.Basic.to_string (`List (Run.canonical_rows res_default.rows)))
    (Yojson.Basic.to_string (`List (Run.canonical_rows res_explicit.rows)));
  List.iter
    (fun (h, arr) ->
      assert_bits ("default/explicit " ^ h) arr (List.assoc h res_explicit.pnl))
    res_default.pnl;
  let pa = Array.map Money.float_of prices_a
  and pb = Array.map Money.float_of prices_b in
  let rets px =
    Array.init n_returns (fun i -> Float.log (px.(i + 1) /. px.(i)))
  in
  let ra = rets pa and rb = rets pb in
  let last_pa = pa.(n_returns) and last_pb = pb.(n_returns) in
  let pnl_h5_sqrt = List.assoc "h5" res_default.pnl in
  Alcotest.check Alcotest.int "sqrt h5 rows" n_returns
    (Array.length pnl_h5_sqrt);
  let sqrt5 = sqrt 5. in
  Array.iteri
    (fun i got ->
      let exp =
        (10. *. last_pa *. (exp (ra.(i) *. sqrt5) -. 1.))
        +. (7. *. last_pb *. (exp (rb.(i) *. sqrt5) -. 1.))
      in
      Alcotest.check eps9 (Printf.sprintf "sqrt_h legacy h5[%d]" i) exp got)
    pnl_h5_sqrt;
  let res_ov =
    Run.run_engine inputs (base_config ~horizon_method:Config.Overlapping ()) ()
  in
  let pnl_ov_h1 = List.assoc "h1" res_ov.pnl in
  assert_bits "overlap h1 = default h1"
    (List.assoc "h1" res_default.pnl)
    pnl_ov_h1;
  let pnl_ov_h5 = List.assoc "h5" res_ov.pnl in
  Alcotest.check Alcotest.int "overlap h5 rows n-h+1"
    (n_returns - 5 + 1)
    (Array.length pnl_ov_h5);
  Array.iteri
    (fun i got ->
      let sa = ref 0. and sb = ref 0. in
      for k = 0 to 4 do
        sa := !sa +. ra.(i + k);
        sb := !sb +. rb.(i + k)
      done;
      let exp =
        (10. *. last_pa *. (exp !sa -. 1.)) +. (7. *. last_pb *. (exp !sb -. 1.))
      in
      Alcotest.check eps9 (Printf.sprintf "overlap h5 scale=1[%d]" i) exp got)
    pnl_ov_h5;
  (* overlapping + BRW: weights have n-h+1 entries and align with windows *)
  let cfg_brw =
    base_config ~horizon_method:Config.Overlapping ~weighting:Config.Brw
      ~horizons:[ 5 ] ()
  in
  let res_brw = Run.run_engine inputs cfg_brw () in
  let arr = List.assoc "h5" res_brw.pnl in
  Alcotest.check Alcotest.int "overlap brw rows"
    (n_returns - 5 + 1)
    (Array.length arr);
  let w = Stats.ewma_weights (n_returns - 5 + 1) cfg_brw.brw_lambda in
  let tail = Stats.var_es arr ~alpha:0.99 ~weights:(Some w) in
  let row = find_summary_var res_brw ~alpha:0.99 ~h:5 in
  Alcotest.check eps "overlap brw var matches weighted rows" tail.var row.value;
  let comps = component_var_rows res_brw ~dim:"position" ~alpha:0.99 ~h:5 in
  let scomp =
    List.fold_left (fun a (r : Run.result_row) -> a +. r.value) 0. comps
  in
  Alcotest.check eps10 "overlap brw component sum = var" row.value scomp;
  List.iter
    (fun (r : Run.result_row) ->
      Alcotest.check
        (Alcotest.option Alcotest.string)
        "overlap component metadata" (Some "band_weighted")
        (slice_string r "component_var_method"))
    comps;
  match List.assoc_opt "component_var_method" res_brw.diagnostics with
  | Some (`String s) ->
      Alcotest.check Alcotest.string "diagnostic metadata" "band_weighted" s
  | _ -> Alcotest.fail "missing component_var_method diagnostic"

(* --- 4. component VaR engine integration: equal + weighted, metadata --- *)

let test_component_engine_metadata () =
  List.iter
    (fun weighting ->
      let label =
        match weighting with Config.Equal -> "equal" | Config.Brw -> "brw"
      in
      let res =
        Run.run_engine inputs (base_config ~weighting ~horizons:[ 1 ] ()) ()
      in
      let summary = find_summary_var res ~alpha:0.99 ~h:1 in
      let comps = component_var_rows res ~dim:"position" ~alpha:0.99 ~h:1 in
      Alcotest.check Alcotest.bool (label ^ " two positions") true
        (List.length comps = 2);
      let total =
        List.fold_left (fun a (r : Run.result_row) -> a +. r.value) 0. comps
      in
      Alcotest.check eps10 (label ^ " components sum = VaR") summary.value total;
      List.iter
        (fun (r : Run.result_row) ->
          Alcotest.check
            (Alcotest.option Alcotest.string)
            (label ^ " component metadata")
            (Some "band_weighted")
            (slice_string r "component_var_method"))
        comps;
      match List.assoc_opt "component_var_method" res.diagnostics with
      | Some (`String s) ->
          Alcotest.check Alcotest.string
            (label ^ " diagnostic metadata")
            "band_weighted" s
      | _ -> Alcotest.fail (label ^ ": missing component_var_method diagnostic"))
    [ Config.Equal; Config.Brw ]

let () =
  Alcotest.run "risk-ai-ris-21a"
    [
      ( "var-methods",
        [
          Alcotest.test_case "config-horizon-method" `Quick
            test_config_horizon_method;
          Alcotest.test_case "component-var-weighting" `Quick
            test_component_var_weighting;
          Alcotest.test_case "overlapping-and-parity" `Slow
            test_overlapping_and_default_parity;
          Alcotest.test_case "component-engine-metadata" `Slow
            test_component_engine_metadata;
        ] );
    ]

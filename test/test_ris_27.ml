(** RIS-27 tests: multi-horizon VaR/ES and VaR limit utilisation.

    Fixture-free synthetic two-equity book (same construction as RIS-21a) so
    tests run without generated fixtures. Covers single-horizon bit identity,
    one VaR/ES result per requested horizon, per-horizon sqrt_h/overlapping
    behaviour, amount and pct_nav limit utilisation with breach boundary, absent
    utilisation without a limit, config hash stability, validation, the pure
    portfolio-settings mapping, and the persistence payload contract. *)

open Risk_core
open Risk_engine

let eps = Alcotest.float 1e-12
let eps9 = Alcotest.float 1e-9
let eps10 = Alcotest.float 1e-10
let money s = Money.decimal_of_string s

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

let base_config ?(horizon_method = Config.Sqrt_h) ?(horizons = [ 1; 5; 20 ])
    ?(confidences = [ 0.99 ]) ?(var_limit = None) () : Config.run_config =
  {
    Config.default with
    history_days = n_returns;
    horizons;
    horizon_method;
    confidences;
    component_confidence = 0.99;
    stress = [];
    historical_windows = [];
    worst_window_days = 0;
    chunk_size = 64;
    method_ = Config.Historical;
    var_limit;
  }

let limit limit_type value horizon_days confidence =
  Some { Config.limit_type; value; horizon_days; confidence }

let find_summary ?(measure = "var") (res : Run.engine_result) ~alpha ~h =
  List.find_opt
    (fun (r : Run.result_row) ->
      r.view = "summary" && r.measure = measure
      &&
      match
        ( List.assoc_opt "confidence" r.slice,
          List.assoc_opt "horizon_days" r.slice )
      with
      | Some (`Float c), Some (`Int hh) ->
          abs_float (c -. alpha) < 1e-15 && hh = h
      | _ -> false)
    res.rows

let find_summary_exn ?measure res ~alpha ~h =
  match find_summary ?measure res ~alpha ~h with
  | Some r -> r
  | None -> Alcotest.failf "missing summary row h=%d alpha=%g" h alpha

let nav_of (res : Run.engine_result) =
  match
    List.find_opt
      (fun (r : Run.result_row) -> r.view = "summary" && r.measure = "nav")
      res.rows
  with
  | Some r -> r.value
  | None -> Alcotest.fail "missing nav row"

let rows_for_horizon (res : Run.engine_result) h =
  List.filter
    (fun (r : Run.result_row) ->
      match List.assoc_opt "horizon_days" r.slice with
      | Some (`Int hh) -> hh = h
      | _ -> false)
    res.rows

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

let assert_pnl_bits name expected actual =
  Alcotest.check
    (Alcotest.list Alcotest.string)
    (name ^ " horizons") (List.map fst expected) (List.map fst actual);
  List.iter
    (fun (h, arr) -> assert_bits (name ^ " " ^ h) arr (List.assoc h actual))
    expected

let baseline_config_hash = "a8c911f139dc5c0c030cb3ed4f771740"

let config_hash c =
  Digest.to_hex (Digest.string (Config.to_yojson c |> Yojson.Basic.to_string))

let has_key key = function `Assoc l -> List.mem_assoc key l | _ -> false

let expect_invalid_arg ~needle f =
  match
    try
      ignore (f ());
      None
    with Invalid_argument msg -> Some msg
  with
  | Some msg ->
      let lmsg = String.length msg and lneedle = String.length needle in
      let rec contains i =
        i + lneedle <= lmsg
        && (String.sub msg i lneedle = needle || contains (i + 1))
      in
      if not (lneedle = 0 || contains 0) then
        Alcotest.failf "expected %S in error %S" needle msg
  | None -> Alcotest.failf "expected Invalid_argument containing %S" needle

let expect_engine_error ~needle f =
  match
    try
      ignore (f ());
      None
    with Run.Engine_config_error msg -> Some msg
  with
  | Some msg ->
      let lmsg = String.length msg and lneedle = String.length needle in
      let rec contains i =
        i + lneedle <= lmsg
        && (String.sub msg i lneedle = needle || contains (i + 1))
      in
      if not (lneedle = 0 || contains 0) then
        Alcotest.failf "expected %S in error %S" needle msg
  | None -> Alcotest.failf "expected Engine_config_error containing %S" needle

(* --- 1. default hash + single-horizon bit identity --- *)

let test_default_single_horizon_bit_identical () =
  let default = Config.default in
  Alcotest.check Alcotest.string "default config hash unchanged"
    baseline_config_hash (config_hash default);
  Alcotest.check Alcotest.bool "default omits var_limit" false
    (has_key "var_limit" (Config.to_yojson default));
  let cfg1 = base_config ~horizons:[ 1 ] () in
  let r1 = Run.run_engine inputs cfg1 () in
  let roundtrip = Config.of_yojson (Config.to_yojson cfg1) in
  let r1_rt = Run.run_engine inputs roundtrip () in
  Alcotest.check Alcotest.string "single horizon rows bit-identical"
    (Yojson.Basic.to_string (`List (Run.canonical_rows r1.rows)))
    (Yojson.Basic.to_string (`List (Run.canonical_rows r1_rt.rows)));
  assert_pnl_bits "single horizon roundtrip" r1.pnl r1_rt.pnl;
  let multi =
    Run.run_engine inputs (base_config ~horizons:[ 1; 5; 20 ] ()) ()
  in
  assert_bits "h1 pnl identical in multi" (List.assoc "h1" r1.pnl)
    (List.assoc "h1" multi.pnl);
  Alcotest.check Alcotest.string "h1 rows identical in multi"
    (Yojson.Basic.to_string
       (`List (Run.canonical_rows (rows_for_horizon r1 1))))
    (Yojson.Basic.to_string
       (`List (Run.canonical_rows (rows_for_horizon multi 1))));
  Alcotest.check Alcotest.bool "single horizon has no var_limit" true
    (r1.var_limit = None)

(* --- 2. multiple horizons -> one VaR/ES result per horizon --- *)

let test_multiple_horizons_one_result_per_horizon () =
  let res = Run.run_engine inputs (base_config ~horizons:[ 1; 5; 20 ] ()) () in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "pnl horizons" [ "h1"; "h5"; "h20" ] (List.map fst res.pnl);
  List.iter
    (fun h ->
      let var_row = find_summary_exn res ~alpha:0.99 ~h in
      let es_row = find_summary_exn ~measure:"es" res ~alpha:0.99 ~h in
      let pnl_h = List.assoc ("h" ^ string_of_int h) res.pnl in
      let tail = Stats.var_es pnl_h ~alpha:0.99 ~weights:None in
      Alcotest.check eps
        (Printf.sprintf "h%d var equals direct tail" h)
        tail.var var_row.value;
      Alcotest.check eps
        (Printf.sprintf "h%d es equals direct tail" h)
        tail.es es_row.value;
      let var_count =
        List.length
          (List.filter
             (fun (r : Run.result_row) ->
               r.view = "summary" && r.measure = "var"
               &&
               match List.assoc_opt "horizon_days" r.slice with
               | Some (`Int hh) -> hh = h
               | _ -> false)
             res.rows)
      in
      Alcotest.check Alcotest.int
        (Printf.sprintf "one summary var for h%d" h)
        1 var_count;
      let comps =
        List.filter
          (fun (r : Run.result_row) ->
            r.view = "component"
            && r.dimension = Some "position"
            && r.measure = "var"
            &&
            match List.assoc_opt "horizon_days" r.slice with
            | Some (`Int hh) -> hh = h
            | _ -> false)
          res.rows
      in
      Alcotest.check Alcotest.int
        (Printf.sprintf "component vars for h%d" h)
        2 (List.length comps);
      let sum =
        List.fold_left (fun a (r : Run.result_row) -> a +. r.value) 0. comps
      in
      Alcotest.check eps10
        (Printf.sprintf "components sum to var h%d" h)
        var_row.value sum)
    [ 1; 5; 20 ];
  Alcotest.check Alcotest.bool "no limit result by default" true
    (res.var_limit = None)

(* --- 3. horizon_method is honoured for every horizon --- *)

let test_horizon_method_per_horizon () =
  let horizons = [ 1; 5; 20 ] in
  let r_sqrt =
    Run.run_engine inputs
      (base_config ~horizon_method:Config.Sqrt_h ~horizons ())
      ()
  in
  let r_ov =
    Run.run_engine inputs
      (base_config ~horizon_method:Config.Overlapping ~horizons ())
      ()
  in
  List.iter
    (fun h ->
      let pnl_sqrt = List.assoc ("h" ^ string_of_int h) r_sqrt.pnl in
      let pnl_ov = List.assoc ("h" ^ string_of_int h) r_ov.pnl in
      let expected_len = if h = 1 then n_returns else n_returns - h + 1 in
      Alcotest.check Alcotest.int
        (Printf.sprintf "sqrt_h pnl length h%d" h)
        n_returns (Array.length pnl_sqrt);
      Alcotest.check Alcotest.int
        (Printf.sprintf "overlapping pnl length h%d" h)
        expected_len (Array.length pnl_ov);
      List.iter
        (fun (label, res) ->
          let pnl = List.assoc ("h" ^ string_of_int h) res.Run.pnl in
          let tail = Stats.var_es pnl ~alpha:0.99 ~weights:None in
          let row = find_summary_exn res ~alpha:0.99 ~h in
          Alcotest.check eps9
            (Printf.sprintf "%s var from pnl h%d" label h)
            tail.var row.value)
        [ ("sqrt_h", r_sqrt); ("overlapping", r_ov) ];
      let direct =
        Run.run_engine inputs
          (base_config
             ~horizon_method:
               (if h = 1 then Config.Sqrt_h else Config.Overlapping)
             ~horizons:[ h ] ())
          ()
      in
      let label = if h = 1 then "sqrt_h" else "overlapping" in
      let direct_var = find_summary_exn direct ~alpha:0.99 ~h in
      let multi_var = find_summary_exn r_ov ~alpha:0.99 ~h in
      Alcotest.check eps9
        (Printf.sprintf "%s h%d matches direct run" label h)
        direct_var.value multi_var.value;
      assert_bits
        (Printf.sprintf "%s h%d pnl matches direct run" label h)
        (List.assoc ("h" ^ string_of_int h) direct.pnl)
        (List.assoc ("h" ^ string_of_int h) r_ov.pnl))
    horizons;
  assert_bits "overlap h1 = sqrt h1"
    (List.assoc "h1" r_sqrt.pnl)
    (List.assoc "h1" r_ov.pnl);
  let v5s = (find_summary_exn r_sqrt ~alpha:0.99 ~h:5).value in
  let v5o = (find_summary_exn r_ov ~alpha:0.99 ~h:5).value in
  Alcotest.check Alcotest.bool "sqrt_h and overlapping differ at h5" true
    (abs_float (v5s -. v5o) > 1e-9);
  expect_engine_error ~needle:"overlapping horizon" (fun () ->
      Run.run_engine inputs
        (base_config ~horizon_method:Config.Overlapping
           ~horizons:[ n_returns + 1 ]
           ())
        ())

(* --- 4. amount limit utilisation, below/equal/above, no-limit absent --- *)

let test_limit_amount_utilisation_and_breach () =
  let cfg0 = base_config ~horizons:[ 1; 5; 20 ] () in
  let r0 = Run.run_engine inputs cfg0 () in
  let nav = nav_of r0 in
  let var5 = (find_summary_exn r0 ~alpha:0.99 ~h:5).value in
  Alcotest.check Alcotest.bool "positive VaR" true (var5 > 0.);
  Alcotest.check Alcotest.bool "no limit result" true (r0.var_limit = None);
  Alcotest.check Alcotest.bool "no utilisation row without limit" true
    (find_summary ~measure:"var_limit_utilisation" r0 ~alpha:0.99 ~h:5 = None);
  let cases =
    [
      ("below", var5 *. 2., 0.5, false, var5);
      ("equal", var5, 1.0, false, 0.);
      ("above", var5 *. 0.5, 2.0, true, -.var5 *. 0.5);
    ]
  in
  List.iter
    (fun (label, limit_value, want_util, want_breach, want_remaining) ->
      let cfg =
        base_config ~horizons:[ 1; 5; 20 ]
          ~var_limit:(limit Config.Amount limit_value 5 0.99)
          ()
      in
      let res = Run.run_engine inputs cfg () in
      match res.var_limit with
      | None -> Alcotest.failf "%s: missing var_limit result" label
      | Some lr ->
          Alcotest.check Alcotest.bool (label ^ " type amount") true
            (lr.limit_type = Config.Amount);
          Alcotest.check eps (label ^ " limit value") limit_value lr.value;
          Alcotest.check eps (label ^ " limit_amount") limit_value
            lr.limit_amount;
          Alcotest.check Alcotest.string (label ^ " currency") "EUR" lr.currency;
          Alcotest.check Alcotest.int (label ^ " horizon") 5 lr.horizon_days;
          Alcotest.check eps (label ^ " confidence") 0.99 lr.confidence;
          Alcotest.check eps (label ^ " var = VaR") var5 lr.var;
          Alcotest.check eps9
            (label ^ " utilisation = VaR/limit")
            want_util lr.utilisation;
          Alcotest.check eps
            (label ^ " utilisation equals var/limit")
            (lr.var /. lr.limit_amount)
            lr.utilisation;
          Alcotest.check eps (label ^ " remaining") want_remaining lr.remaining;
          Alcotest.check Alcotest.bool (label ^ " breach") want_breach lr.breach;
          let row =
            find_summary_exn ~measure:"var_limit_utilisation" res ~alpha:0.99
              ~h:5
          in
          Alcotest.check eps9 (label ^ " row utilisation") want_util row.value;
          Alcotest.check Alcotest.bool (label ^ " row breach") want_breach
            (match List.assoc_opt "breach" row.slice with
            | Some (`Bool b) -> b
            | _ -> false);
          Alcotest.check eps
            (label ^ " row limit_amount")
            limit_value
            (match List.assoc_opt "limit_amount" row.slice with
            | Some (`Float x) -> x
            | _ -> Float.nan);
          Alcotest.check eps (label ^ " row var") var5
            (match List.assoc_opt "var" row.slice with
            | Some (`Float x) -> x
            | _ -> Float.nan);
          Alcotest.check eps (label ^ " row remaining") want_remaining
            (match List.assoc_opt "remaining" row.slice with
            | Some (`Float x) -> x
            | _ -> Float.nan);
          Alcotest.check eps (label ^ " nav unchanged") nav (nav_of r0))
    cases

(* --- 5. pct_nav limit + NAV edge behaviour --- *)

let test_limit_pct_nav_utilisation () =
  let r0 = Run.run_engine inputs (base_config ~horizons:[ 1; 5 ] ()) () in
  let nav = nav_of r0 in
  let var5 = (find_summary_exn r0 ~alpha:0.99 ~h:5).value in
  let limit_value = 0.05 in
  let cfg =
    base_config ~horizons:[ 1; 5 ]
      ~var_limit:(limit Config.Pct_nav limit_value 5 0.99)
      ()
  in
  let res = Run.run_engine inputs cfg () in
  match res.var_limit with
  | None -> Alcotest.fail "missing pct_nav var_limit result"
  | Some lr ->
      let limit_amount = limit_value *. nav in
      Alcotest.check Alcotest.bool "type pct_nav" true
        (lr.limit_type = Config.Pct_nav);
      Alcotest.check eps "limit_amount = value * NAV" limit_amount
        lr.limit_amount;
      Alcotest.check eps "utilisation = var / (value*nav)"
        (var5 /. limit_amount) lr.utilisation;
      Alcotest.check eps "remaining = limit_amount - var" (limit_amount -. var5)
        lr.remaining;
      Alcotest.check Alcotest.bool "breach strict var > limit" true
        (lr.breach = (var5 > limit_amount));
      let row =
        find_summary_exn ~measure:"var_limit_utilisation" res ~alpha:0.99 ~h:5
      in
      Alcotest.check eps9 "row utilisation matches" lr.utilisation row.value;
      let l =
        {
          Config.limit_type = Config.Pct_nav;
          value = 0.05;
          horizon_days = 5;
          confidence = 0.99;
        }
      in
      Alcotest.check eps "amount ignores NAV" 10.
        (Run.var_limit_amount ~base:"EUR" ~nav:(-5.)
           { l with limit_type = Config.Amount; value = 10. });
      expect_engine_error ~needle:"positive NAV" (fun () ->
          Run.var_limit_amount ~base:"EUR" ~nav:0. l);
      expect_engine_error ~needle:"positive NAV" (fun () ->
          Run.var_limit_amount ~base:"EUR" ~nav:(-1.) l)

(* --- 6. validation, config serialization/hash, portfolio mapping --- *)

let test_validation_and_portfolio_mapping () =
  expect_invalid_arg ~needle:"horizons" (fun () ->
      Config.validate (base_config ~horizons:[] ()));
  expect_invalid_arg ~needle:"horizons" (fun () ->
      Config.validate (base_config ~horizons:[ 0 ] ()));
  expect_invalid_arg ~needle:"unique" (fun () ->
      Config.validate (base_config ~horizons:[ 1; 1 ] ()));
  expect_invalid_arg ~needle:"var_limit.horizon_days" (fun () ->
      Config.validate
        (base_config ~horizons:[ 1; 5 ]
           ~var_limit:(limit Config.Amount 100. 20 0.99)
           ()));
  expect_invalid_arg ~needle:"var_limit.confidence" (fun () ->
      Config.validate
        (base_config ~horizons:[ 1; 5 ] ~confidences:[ 0.99 ]
           ~var_limit:(limit Config.Amount 100. 5 0.95)
           ()));
  expect_invalid_arg ~needle:"var_limit.value" (fun () ->
      Config.validate
        (base_config ~horizons:[ 1; 5 ]
           ~var_limit:(limit Config.Amount 0. 5 0.99)
           ()));
  (* Config with a limit serializes it; round-trips; hash changes. *)
  let cfg =
    base_config ~horizons:[ 1; 5; 20 ]
      ~var_limit:(limit Config.Pct_nav 0.05 20 0.99)
      ()
  in
  let j = Config.to_yojson cfg in
  Alcotest.check Alcotest.bool "var_limit emitted" true (has_key "var_limit" j);
  let back = Config.of_yojson j in
  Alcotest.check Alcotest.bool "var_limit roundtrip" true
    (match back.var_limit with
    | Some l ->
        l.limit_type = Config.Pct_nav
        && abs_float (l.value -. 0.05) < 1e-15
        && l.horizon_days = 20
        && abs_float (l.confidence -. 0.99) < 1e-15
    | None -> false);
  Alcotest.check Alcotest.bool "non-default config hash differs" true
    (config_hash cfg <> baseline_config_hash);
  (* Pure RIS-23 portfolio-settings mapping. *)
  let ps_json =
    `Assoc
      [
        ("var_horizons", `List [ `Int 1; `Int 5; `Int 20 ]);
        ("confidence", `Float 0.99);
        ("horizon_method", `String "overlapping");
        ( "var_limit",
          `Assoc
            [
              ("type", `String "pct_nav");
              ("value", `String "0.05");
              ("horizon_days", `Int 20);
              ("confidence", `Float 0.99);
            ] );
      ]
  in
  let ps = Portfolio_settings.of_yojson ps_json in
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "ps var_horizons" [ 1; 5; 20 ] ps.Portfolio_settings.var_horizons;
  let mapped = Portfolio_settings.to_config ~base:(base_config ()) ps in
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "mapped horizons" [ 1; 5; 20 ] mapped.Config.horizons;
  Alcotest.check Alcotest.bool "mapped horizon_method" true
    (mapped.horizon_method = Config.Overlapping);
  Alcotest.check
    (Alcotest.list (Alcotest.float 1e-15))
    "mapped confidences" [ 0.99 ] mapped.confidences;
  Alcotest.check eps "mapped component confidence" 0.99
    mapped.component_confidence;
  (match mapped.var_limit with
  | Some l ->
      Alcotest.check Alcotest.bool "mapped limit type" true
        (l.limit_type = Config.Pct_nav);
      Alcotest.check eps "mapped limit value" 0.05 l.value;
      Alcotest.check Alcotest.int "mapped limit horizon" 20 l.horizon_days;
      Alcotest.check eps "mapped limit confidence" 0.99 l.confidence
  | None -> Alcotest.fail "mapped var_limit missing");
  let ps_round =
    Portfolio_settings.to_yojson ps |> Portfolio_settings.of_yojson
  in
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "ps json roundtrip" ps.Portfolio_settings.var_horizons
    ps_round.Portfolio_settings.var_horizons;
  (* Reject limits not covered by the mapped computed set. *)
  let bad_horizon =
    { ps with Portfolio_settings.var_limit = limit Config.Amount 100. 10 0.99 }
  in
  expect_invalid_arg ~needle:"var_limit.horizon_days" (fun () ->
      Portfolio_settings.to_config bad_horizon);
  let bad_conf =
    { ps with Portfolio_settings.var_limit = limit Config.Amount 100. 5 0.95 }
  in
  expect_invalid_arg ~needle:"var_limit.confidence" (fun () ->
      Portfolio_settings.to_config bad_conf);
  let bad_dup = { ps with Portfolio_settings.var_horizons = [ 1; 1 ] } in
  expect_invalid_arg ~needle:"unique" (fun () ->
      Portfolio_settings.to_config bad_dup);
  let bad_empty = { ps with Portfolio_settings.var_horizons = [] } in
  expect_invalid_arg ~needle:"horizons" (fun () ->
      Portfolio_settings.to_config bad_empty)

(* --- 7. partial-config path (RIS-24 merge) --- *)

let partial_error_field j =
  match Config.of_partial_yojson j with
  | Ok _ -> Alcotest.fail "expected partial config error"
  | Error e -> e.Config.field

let test_partial_config_horizons_and_limit () =
  let config =
    match
      Config.of_partial_yojson
        (`Assoc
           [
             ("confidences", `List [ `Float 0.99 ]);
             ("horizons", `List [ `Int 1; `Int 5; `Int 20 ]);
             ( "var_limit",
               `Assoc
                 [
                   ("type", `String "pct_nav");
                   ("value", `Float 0.05);
                   ("horizon_days", `Int 20);
                   ("confidence", `Float 0.99);
                 ] );
           ])
    with
    | Ok c -> c
    | Error e ->
        Alcotest.failf "unexpected partial config error at %s: %s"
          e.Config.field e.message
  in
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "partial horizons" [ 1; 5; 20 ] config.Config.horizons;
  Alcotest.check
    (Alcotest.list (Alcotest.float 1e-15))
    "partial confidences" [ 0.99 ] config.Config.confidences;
  (match config.Config.var_limit with
  | Some l ->
      Alcotest.check Alcotest.bool "partial limit type" true
        (l.limit_type = Config.Pct_nav);
      Alcotest.check eps "partial limit value" 0.05 l.value;
      Alcotest.check Alcotest.int "partial limit horizon" 20 l.horizon_days;
      Alcotest.check eps "partial limit confidence" 0.99 l.confidence
  | None -> Alcotest.fail "partial var_limit missing");
  let invalid_value =
    `Assoc
      [
        ( "var_limit",
          `Assoc
            [
              ("type", `String "amount");
              ("value", `Int (-5));
              ("horizon_days", `Int 1);
              ("confidence", `Float 0.99);
            ] );
      ]
  in
  Alcotest.check Alcotest.string "invalid var_limit.value field"
    "config.var_limit.value"
    ("config." ^ partial_error_field invalid_value);
  let invalid_value_type =
    `Assoc
      [
        ( "var_limit",
          `Assoc
            [
              ("type", `String "amount");
              ("value", `String "not-a-number");
              ("horizon_days", `Int 1);
              ("confidence", `Float 0.99);
            ] );
      ]
  in
  Alcotest.check Alcotest.string "invalid var_limit.value type field"
    "config.var_limit.value"
    ("config." ^ partial_error_field invalid_value_type);
  let invalid_type =
    `Assoc
      [
        ( "var_limit",
          `Assoc
            [
              ("type", `String "not_a_type");
              ("value", `Float 10.);
              ("horizon_days", `Int 1);
              ("confidence", `Float 0.99);
            ] );
      ]
  in
  Alcotest.check Alcotest.string "invalid var_limit.type field"
    "config.var_limit.type"
    ("config." ^ partial_error_field invalid_type);
  let duplicate_horizons = `Assoc [ ("horizons", `List [ `Int 1; `Int 1 ]) ] in
  Alcotest.check Alcotest.string "duplicate horizons field" "config.horizons"
    ("config." ^ partial_error_field duplicate_horizons);
  let unbounded_horizon =
    `Assoc
      [
        ("horizons", `List [ `Int 1; `Int 5 ]);
        ( "var_limit",
          `Assoc
            [
              ("type", `String "amount");
              ("value", `Float 100.);
              ("horizon_days", `Int 20);
              ("confidence", `Float 0.99);
            ] );
      ]
  in
  Alcotest.check Alcotest.string "var_limit.horizon_days field"
    "config.var_limit.horizon_days"
    ("config." ^ partial_error_field unbounded_horizon);
  let unconfigured_confidence =
    `Assoc
      [
        ("confidences", `List [ `Float 0.99 ]);
        ("horizons", `List [ `Int 1; `Int 5 ]);
        ( "var_limit",
          `Assoc
            [
              ("type", `String "amount");
              ("value", `Float 100.);
              ("horizon_days", `Int 5);
              ("confidence", `Float 0.95);
            ] );
      ]
  in
  Alcotest.check Alcotest.string "var_limit.confidence field"
    "config.var_limit.confidence"
    ("config." ^ partial_error_field unconfigured_confidence)

(* --- 8. persistence payload contract (multi-horizon + limit utilisation) --- *)

let test_persistence_roundtrip () =
  let cfg =
    base_config ~horizons:[ 1; 5; 20 ]
      ~var_limit:(limit Config.Amount 250. 5 0.99)
      ()
  in
  let svc =
    Risk_api.Service.make (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))
  in
  let job =
    Lwt_main.run
      (let open Lwt.Infix in
       Risk_api.Service.submit svc ~inputs ~config:cfg >>= fun j ->
       Risk_api.Service.await ~timeout_s:60. svc j.Risk_api.Job.id)
  in
  Alcotest.check Alcotest.string "job done" "done"
    (Risk_api.Job.string_of_status job.Risk_api.Job.status);
  Alcotest.check Alcotest.bool "job has var_limit" true
    (job.Risk_api.Job.var_limit <> None);
  let job_json = Risk_api.Job.to_yojson job in
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "pnl_horizons" [ "h1"; "h5"; "h20" ]
    (match job_json with
    | `Assoc l -> (
        match List.assoc_opt "pnl_horizons" l with
        | Some (`List xs) -> List.map (function `String s -> s | _ -> "") xs
        | _ -> [])
    | _ -> []);
  Alcotest.check Alcotest.bool "job json has var_limit" true
    (has_key "var_limit" job_json);
  let payload = Risk_api.Job.payload_to_yojson job in
  let round =
    Risk_api.Job.payload_of_yojson
      (Yojson.Basic.from_string (Yojson.Basic.to_string payload))
  in
  Alcotest.check Alcotest.bool "roundtrip has var_limit" true
    (match round.Risk_api.Job.var_limit with Some _ -> true | None -> false);
  (match (job.Risk_api.Job.var_limit, round.Risk_api.Job.var_limit) with
  | Some a, Some b ->
      Alcotest.check eps "persisted utilisation" a.utilisation b.utilisation;
      Alcotest.check eps "persisted limit_amount" a.limit_amount b.limit_amount;
      Alcotest.check eps "persisted var" a.var b.var;
      Alcotest.check eps "persisted remaining" a.remaining b.remaining;
      Alcotest.check Alcotest.bool "persisted breach" a.breach b.breach;
      Alcotest.check Alcotest.int "persisted horizon" a.horizon_days
        b.horizon_days;
      Alcotest.check eps "persisted confidence" a.confidence b.confidence
  | _ -> Alcotest.fail "persisted var_limit mismatch");
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "persisted pnl horizons"
    (List.map fst job.Risk_api.Job.pnl)
    (List.map fst round.Risk_api.Job.pnl);
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "persisted config horizons" [ 1; 5; 20 ]
    round.Risk_api.Job.config.Config.horizons;
  let limit_rows =
    List.filter
      (fun j ->
        match j with
        | `Assoc l -> (
            match List.assoc_opt "measure" l with
            | Some (`String "var_limit_utilisation") -> true
            | _ -> false)
        | _ -> false)
      round.Risk_api.Job.rows
  in
  Alcotest.check Alcotest.int "persisted utilisation row" 1
    (List.length limit_rows);
  (* No-limit job leaves var_limit absent from the payload. *)
  let no_limit_cfg = base_config ~horizons:[ 1 ] () in
  let job0 =
    Lwt_main.run
      (let open Lwt.Infix in
       Risk_api.Service.submit svc ~inputs ~config:no_limit_cfg >>= fun j ->
       Risk_api.Service.await ~timeout_s:60. svc j.Risk_api.Job.id)
  in
  Alcotest.check Alcotest.bool "no-limit job result absent" true
    (job0.Risk_api.Job.var_limit = None);
  Alcotest.check Alcotest.bool "no-limit payload omits var_limit" false
    (has_key "var_limit" (Risk_api.Job.payload_to_yojson job0));
  let round0 =
    Risk_api.Job.payload_of_yojson
      (Yojson.Basic.from_string
         (Yojson.Basic.to_string (Risk_api.Job.payload_to_yojson job0)))
  in
  Alcotest.check Alcotest.bool "no-limit roundtrip none" true
    (round0.Risk_api.Job.var_limit = None)

let () =
  Alcotest.run "risk-ai-ris-27"
    [
      ( "horizons",
        [
          Alcotest.test_case "default-single-horizon-bit-identical" `Quick
            test_default_single_horizon_bit_identical;
          Alcotest.test_case "multiple-horizons-one-result-per-horizon" `Quick
            test_multiple_horizons_one_result_per_horizon;
          Alcotest.test_case "horizon-method-per-horizon" `Quick
            test_horizon_method_per_horizon;
        ] );
      ( "limits",
        [
          Alcotest.test_case "amount-utilisation-and-breach-boundary" `Quick
            test_limit_amount_utilisation_and_breach;
          Alcotest.test_case "pct-nav-utilisation-and-nav-edges" `Quick
            test_limit_pct_nav_utilisation;
          Alcotest.test_case "validation-and-portfolio-mapping" `Quick
            test_validation_and_portfolio_mapping;
        ] );
      ( "partial-config",
        [
          Alcotest.test_case "horizons-and-var-limit" `Quick
            test_partial_config_horizons_and_limit;
        ] );
      ( "persistence",
        [
          Alcotest.test_case "payload-roundtrip" `Quick
            test_persistence_roundtrip;
        ] );
    ]

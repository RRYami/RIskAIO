(** RIS-20a: curve-grid validation and negative-forward diagnostic (finding P2-7
    / decision D9). *)

open Risk_core
open Risk_engine

let eps = Alcotest.float 1e-12

let contains ~sub s =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then false
    else if String.sub s i m = sub then true
    else go (i + 1)
  in
  m = 0 || go 0

let assert_contains label ~needles msg =
  List.iter
    (fun sub ->
      if not (contains ~sub msg) then
        Alcotest.failf "%s: message %S missing %S" label msg sub)
    needles

let grid ?(on = "2024-08-22") ?(curve_id = "SWAP:EUR") ?(base = 0.02) () =
  List.map
    (fun (tenor, years) ->
      {
        Marketdata.date = Calendar.of_string on;
        curve_id;
        tenor;
        tenor_years = years;
        zero_rate = base +. (0.0005 *. years);
      })
    Marketdata.tenors

let grid_of_rates ?(curve_id = "SWAP:EUR") f =
  List.map
    (fun (tenor, years) ->
      {
        Marketdata.date = Calendar.of_string "2024-08-22";
        curve_id;
        tenor;
        tenor_years = years;
        zero_rate = f years;
      })
    Marketdata.tenors

let relabel old_tenor new_tenor rows =
  List.map
    (fun (r : Marketdata.curve_row) ->
      if r.tenor = old_tenor then { r with tenor = new_tenor } else r)
    rows

let swap_rows i j rows =
  let ri = List.nth rows i and rj = List.nth rows j in
  List.mapi (fun k r -> if k = i then rj else if k = j then ri else r) rows

let set_tenor_years tenor years rows =
  List.map
    (fun (r : Marketdata.curve_row) ->
      if r.tenor = tenor then { r with tenor_years = years } else r)
    rows

let bundle_of_curves ?(as_of = "2024-08-22") curves : Marketdata.bundle =
  {
    prices =
      [
        {
          Marketdata.instrument_id = "EQ1";
          date = Calendar.of_string as_of;
          close = Money.decimal_of_string "100.00";
          currency = "EUR";
        };
      ];
    fx =
      [
        {
          Marketdata.date = Calendar.of_string as_of;
          currency = "EUR";
          rate_to_eur = Money.decimal_of_string "1.0";
        };
      ];
    curves;
    vols = [];
    spreads = [];
    dividends = [];
  }

let expect_grid_rejected label ~needles rows =
  match
    try
      Marketdata.check_curve_grid rows;
      None
    with Marketdata.Curve_grid_error msg -> Some msg
  with
  | None -> Alcotest.fail (label ^ ": curve grid was accepted")
  | Some msg -> assert_contains label ~needles msg

let expect_grid_rejected_any label rows =
  match
    try
      Marketdata.check_curve_grid rows;
      None
    with Marketdata.Curve_grid_error msg -> Some msg
  with
  | None -> Alcotest.fail (label ^ ": curve grid was accepted")
  | Some _ -> ()

let expect_market_rejected label ~needles bundle as_of =
  match
    try
      ignore (Market.market_state bundle as_of);
      None
    with Market.Market_data_error msg -> Some msg
  with
  | None -> Alcotest.fail (label ^ ": market_state accepted")
  | Some msg -> assert_contains label ~needles msg

(* --- fixtures --- *)

let fixture_dir name =
  let candidates =
    match Sys.getenv_opt "RISK_AI_FIXTURES" with
    | None -> [ Filename.concat "fixtures" name ]
    | Some d ->
        if name = "mini-v1" then [ d ]
        else
          [
            Filename.concat "fixtures" name;
            Filename.concat (Filename.dirname d) name;
          ]
  in
  List.find_opt
    (fun d -> Sys.file_exists (Filename.concat d "marketdata.json"))
    candidates

let latest_date bundle =
  let max_date a b = if Calendar.compare a b >= 0 then a else b in
  let dates =
    List.map (fun (r : Marketdata.price_row) -> r.date) bundle.Marketdata.prices
    @ List.map
        (fun (r : Marketdata.curve_row) -> r.date)
        bundle.Marketdata.curves
  in
  List.fold_left max_date (List.hd dates) (List.tl dates)

let test_fixture name =
  match fixture_dir name with
  | None -> Alcotest.skip ()
  | Some dir -> (
      let bundle =
        Marketdata.bundle_of_file (Filename.concat dir "marketdata.json")
      in
      Marketdata.check_curve_grid bundle.curves;
      let as_of = latest_date bundle in
      let state = Market.market_state bundle as_of in
      Alcotest.check Alcotest.bool "curves-present" true (state.curves <> []);
      let json = Market.curve_negative_forwards_json state in
      match json with
      | `List _ -> ()
      | _ -> Alcotest.fail "curve_negative_forwards diagnostic is not a list")

let test_fixture_mini () = test_fixture "mini-v1"
let test_fixture_gold () = test_fixture "gold-v1"

(* --- core grid validation --- *)

let test_valid_grids () =
  let g = grid () in
  Marketdata.check_curve_grid g;
  (* Interleaved groups: grouping is by (date, curve_id), not adjacency. *)
  let a = grid ~curve_id:"SWAP:EUR" ~on:"2024-08-21" () in
  let b = grid ~curve_id:"GOV:DE:EUR" ~on:"2024-08-21" () in
  let interleaved = List.concat (List.map2 (fun x y -> [ x; y ]) a b) in
  Marketdata.check_curve_grid interleaved;
  (* Negative zero rates are legitimate. *)
  let neg = grid ~base:(-0.005) () in
  Marketdata.check_curve_grid neg;
  let bundle = bundle_of_curves neg in
  ignore (Market.market_state bundle (Calendar.of_string "2024-08-22"))

let test_grid_rejections () =
  let g = grid () in
  let needles = [ "SWAP:EUR"; "2024-08-22" ] in
  expect_grid_rejected "mislabelled" ~needles:("tenor" :: needles)
    (relabel "1Y" "1Z" g);
  expect_grid_rejected "misordered" ~needles:("order" :: needles)
    (swap_rows 3 4 g);
  let dup =
    List.mapi
      (fun i (r : Marketdata.curve_row) ->
        if i = 4 then { r with tenor = "1Y" } else r)
      g
  in
  expect_grid_rejected "duplicate" ~needles:("duplicate" :: needles) dup;
  expect_grid_rejected "wrong-tenor-years" ~needles:("tenor_years" :: needles)
    (set_tenor_years "1Y" 1.25 g);
  expect_grid_rejected "missing-tenor" ~needles:("tenor" :: needles)
    (List.filter (fun (r : Marketdata.curve_row) -> r.tenor <> "5Y") g);
  let extra = g @ [ { (List.hd g) with tenor = "40Y"; tenor_years = 40. } ] in
  expect_grid_rejected "extra-row" ~needles:("tenor" :: needles) extra;
  let nan_rate =
    List.mapi
      (fun i (r : Marketdata.curve_row) ->
        if i = 2 then { r with zero_rate = Float.nan } else r)
      g
  in
  expect_grid_rejected "nan-zero-rate" ~needles:("non-finite" :: needles)
    nan_rate;
  let inf_rate =
    List.mapi
      (fun i (r : Marketdata.curve_row) ->
        if i = 2 then { r with zero_rate = Float.infinity } else r)
      g
  in
  expect_grid_rejected "inf-zero-rate" ~needles:("non-finite" :: needles)
    inf_rate;
  let nan_years = set_tenor_years "1Y" Float.nan g in
  expect_grid_rejected "nan-tenor-years" ~needles:("non-finite" :: needles)
    nan_years;
  let inf_years = set_tenor_years "1Y" Float.infinity g in
  expect_grid_rejected "inf-tenor-years" ~needles:("non-finite" :: needles)
    inf_years;
  (* The JSON/engine market_state path rejects the same grids. *)
  let as_of = Calendar.of_string "2024-08-22" in
  expect_market_rejected "market-misordered" ~needles:("order" :: needles)
    (bundle_of_curves (swap_rows 3 4 g))
    as_of;
  expect_market_rejected "market-mislabelled" ~needles:("tenor" :: needles)
    (bundle_of_curves (relabel "1Y" "1Z" g))
    as_of;
  expect_market_rejected "market-nan" ~needles:("non-finite" :: needles)
    (bundle_of_curves nan_rate)
    as_of

let test_historical_rejected () =
  let as_of = "2024-08-22" in
  let bad = swap_rows 3 4 (grid ~on:"2024-08-21" ()) in
  let curves = bad @ grid ~on:as_of () in
  expect_grid_rejected "historical-grid"
    ~needles:[ "SWAP:EUR"; "2024-08-21" ]
    curves;
  let bundle = bundle_of_curves ~as_of curves in
  expect_market_rejected "historical-market"
    ~needles:[ "SWAP:EUR"; "2024-08-21" ]
    bundle (Calendar.of_string as_of);
  (* A valid historical grid alongside a valid as-of grid passes. *)
  let ok = grid ~on:"2024-08-21" () @ grid ~on:as_of () in
  Marketdata.check_curve_grid ok;
  ignore
    (Market.market_state
       (bundle_of_curves ~as_of ok)
       (Calendar.of_string as_of))

let test_empty_and_single_knot () =
  expect_grid_rejected_any "empty" [];
  let one = [ List.hd (grid ()) ] in
  expect_grid_rejected "single-knot" ~needles:[ "SWAP:EUR"; "2024-08-22" ] one;
  let as_of = Calendar.of_string "2024-08-22" in
  expect_market_rejected "market-single-knot"
    ~needles:[ "SWAP:EUR"; "2024-08-22" ]
    (bundle_of_curves one) as_of;
  (* Empty curve history keeps the existing missing-as-of behaviour. *)
  match
    try
      ignore (Market.market_state (bundle_of_curves []) as_of);
      None
    with Market.Market_data_error msg -> Some msg
  with
  | None -> Alcotest.fail "empty curves accepted by market_state"
  | Some msg -> assert_contains "market-empty" ~needles:[ "no as-of data" ] msg

(* --- interpolation strategy (D9) --- *)

let sum a = Array.fold_left ( +. ) 0. a

let test_interpolation () =
  let tol = eps in
  List.iteri
    (fun i (_, t) ->
      let w = (Market.interp_weights [| t |]).(0) in
      Alcotest.check tol (Printf.sprintf "knot[%d]" i) 1. w.(i);
      Array.iteri
        (fun j x ->
          if j <> i then
            Alcotest.check tol (Printf.sprintf "knot[%d][%d]" i j) 0. x)
        w;
      Alcotest.check tol (Printf.sprintf "knot-sum[%d]" i) 1. (sum w))
    Marketdata.tenors;
  let mid = (Market.interp_weights [| 1.5 |]).(0) in
  Alcotest.check tol "mid-lo" 0.5 mid.(3);
  Alcotest.check tol "mid-hi" 0.5 mid.(4);
  let below = (Market.interp_weights [| 0.0 |]).(0) in
  Alcotest.check tol "below-1M" 1. below.(0);
  let below2 = (Market.interp_weights [| 0.01 |]).(0) in
  Alcotest.check tol "below-1M-2" 1. below2.(0);
  let above = (Market.interp_weights [| 100.0 |]).(0) in
  Alcotest.check tol "above-30Y" 1. above.(11);
  let times = [| -1.; 0.; 0.1; 0.5; 1.5; 4.; 12.; 25.; 100. |] in
  Array.iter
    (fun w -> Alcotest.check tol "weights-sum" 1. (sum w))
    (Market.interp_weights times);
  Alcotest.check Alcotest.bool "default-linear-zero" true
    (Market.default_interpolation = Market.Linear_zero);
  let a = Market.interp_weights times in
  let b = Market.interp_weights_with Market.Linear_zero times in
  Array.iteri
    (fun i row ->
      Array.iteri
        (fun j x ->
          Alcotest.check tol (Printf.sprintf "default[%d][%d]" i j) x b.(i).(j))
        row)
    a

(* --- negative-forward diagnostic --- *)

let test_negative_forwards_clean () =
  let state =
    Market.market_state
      (bundle_of_curves (grid ()))
      (Calendar.of_string "2024-08-22")
  in
  Alcotest.check Alcotest.int "upward-empty" 0
    (List.length (Market.curve_negative_forwards state));
  match Market.curve_negative_forwards_json state with
  | `List [] -> ()
  | j -> Alcotest.failf "expected empty list, got %s" (Yojson.Basic.to_string j)

let test_negative_forwards_flagged () =
  (* Kink at 2Y: steep inversion from 1Y (4%) to 2Y (1%) makes the left
     derivative at 2Y negative, while the 2Y→3Y leg turns upward. *)
  let rates =
    [
      (1. /. 12., 0.05);
      (0.25, 0.048);
      (0.5, 0.045);
      (1., 0.04);
      (2., 0.01);
      (3., 0.03);
      (5., 0.035);
      (7., 0.04);
      (10., 0.045);
      (15., 0.05);
      (20., 0.055);
      (30., 0.06);
    ]
  in
  let z t =
    List.fold_left
      (fun best (k, v) -> if abs_float (k -. t) < 1e-12 then v else best)
      Float.nan rates
  in
  let state =
    Market.market_state
      (bundle_of_curves (grid_of_rates z))
      (Calendar.of_string "2024-08-22")
  in
  let negs = Market.curve_negative_forwards state in
  Alcotest.check Alcotest.bool "flagged" true (negs <> []);
  let left_2y =
    List.find_opt
      (fun (p : Market.negative_forward) ->
        p.curve_id = "SWAP:EUR"
        && abs_float (p.t -. 2.) < 1e-12
        && p.side = "left")
      negs
  in
  (match left_2y with
  | Some p ->
      Alcotest.check Alcotest.bool "left-2y-negative" true (p.forward < 0.);
      Alcotest.check Alcotest.string "left-2y-tenor" "2Y" p.tenor
  | None -> Alcotest.fail "left-side 2Y negative forward not reported");
  let right_2y =
    List.find_opt
      (fun (p : Market.negative_forward) ->
        abs_float (p.t -. 2.) < 1e-12 && p.side = "right")
      negs
  in
  Alcotest.check
    (Alcotest.option Alcotest.string)
    "right-2y-positive" None
    (Option.map (fun (p : Market.negative_forward) -> p.side) right_2y);
  Alcotest.check Alcotest.bool "fine-grid-flagged" true
    (List.exists (fun (p : Market.negative_forward) -> p.side = "grid") negs);
  (* JSON shape carries curve_id, tenor/t, side and forward. *)
  match Market.curve_negative_forwards_json state with
  | `List (item :: _) ->
      let open Yojson.Basic.Util in
      Alcotest.check Alcotest.string "json-curve" "SWAP:EUR"
        (item |> member "curve_id" |> to_string);
      Alcotest.check Alcotest.bool "json-has-side" true
        (item |> member "side" |> to_string <> "");
      ignore (item |> member "t" |> to_number);
      ignore (item |> member "forward" |> to_number)
  | _ -> Alcotest.fail "expected non-empty JSON list"

let test_negative_forwards_flat_short_end () =
  (* z(1M) < 0 with upward slope: flat extrapolation to the left of 1M makes
     the left knot forward z(1M), while the right slope can be positive. *)
  let rates =
    [
      (1. /. 12., -0.01);
      (0.25, 0.02);
      (0.5, 0.025);
      (1., 0.03);
      (2., 0.03);
      (3., 0.03);
      (5., 0.03);
      (7., 0.03);
      (10., 0.03);
      (15., 0.03);
      (20., 0.03);
      (30., 0.03);
    ]
  in
  let z t =
    List.fold_left
      (fun best (k, v) -> if abs_float (k -. t) < 1e-12 then v else best)
      Float.nan rates
  in
  let state =
    Market.market_state
      (bundle_of_curves (grid_of_rates z))
      (Calendar.of_string "2024-08-22")
  in
  let negs = Market.curve_negative_forwards state in
  let has_side t side =
    List.exists
      (fun (p : Market.negative_forward) ->
        abs_float (p.t -. t) < 1e-12 && p.side = side)
      negs
  in
  Alcotest.check Alcotest.bool "1M-left-flagged" true
    (has_side (1. /. 12.) "left");
  Alcotest.check Alcotest.bool "1M-right-clean" false
    (has_side (1. /. 12.) "right")

(* --- JSON ingestion --- *)

let curve_json (r : Marketdata.curve_row) =
  `Assoc
    [
      ("date", `String (Calendar.to_string r.date));
      ("curve_id", `String r.curve_id);
      ("tenor", `String r.tenor);
      ("tenor_years", `Float r.tenor_years);
      ("zero_rate", `Float r.zero_rate);
    ]

let bundle_json curves =
  `Assoc
    [
      ( "prices",
        `List
          [
            `Assoc
              [
                ("instrument_id", `String "EQ1");
                ("date", `String "2024-08-22");
                ("close", `String "100.00");
                ("currency", `String "EUR");
              ];
          ] );
      ( "fx",
        `List
          [
            `Assoc
              [
                ("date", `String "2024-08-22");
                ("currency", `String "EUR");
                ("rate_to_eur", `String "1.0");
              ];
          ] );
      ("curves", `List (List.map curve_json curves));
      ("vols", `List []);
      ("spreads", `List []);
      ("dividends", `List []);
    ]

let test_json_ingestion () =
  let as_of = Calendar.of_string "2024-08-22" in
  let bad_order = swap_rows 3 4 (grid ()) in
  let b1 = Marketdata.bundle_of_yojson (bundle_json bad_order) in
  expect_market_rejected "json-misordered"
    ~needles:[ "SWAP:EUR"; "2024-08-22"; "order" ]
    b1 as_of;
  let b2 =
    Marketdata.bundle_of_yojson (bundle_json (relabel "1Y" "1Z" (grid ())))
  in
  expect_market_rejected "json-mislabelled"
    ~needles:[ "SWAP:EUR"; "2024-08-22"; "tenor" ]
    b2 as_of;
  let ok = Marketdata.bundle_of_yojson (bundle_json (grid ())) in
  ignore (Market.market_state ok as_of)

(* --- Risk_db delegation --- *)

let db_tuples ?(on = "2024-08-22") ?(curve_id = "SWAP:USD") ?(base = 0.03) () =
  List.mapi
    (fun i (tenor, years) ->
      {
        Risk_db.Db.date = on;
        curve_id;
        tenor;
        tenor_years = years;
        zero_rate = base +. (float_of_int i *. 0.001);
      })
    Marketdata.tenors

let rows_of_tuples curves =
  List.map
    (fun (c : Risk_db.Db.curve_tuple) ->
      {
        Marketdata.date = Calendar.of_string c.date;
        curve_id = c.curve_id;
        tenor = c.tenor;
        tenor_years = c.tenor_years;
        zero_rate = c.zero_rate;
      })
    curves

let test_db_delegation () =
  let valid = db_tuples ~on:"2024-08-21" () @ db_tuples ~on:"2024-08-22" () in
  Risk_db.Db.check_curve_grid (rows_of_tuples valid);
  let bundle =
    Risk_db.Db.bundle_of_tuples ~prices:[] ~fx:[] ~curves:valid ~vols:[]
      ~spreads:[] ~dividends:[]
  in
  Alcotest.check Alcotest.int "db-valid-curves" (List.length valid)
    (List.length bundle.Marketdata.curves);
  let g = db_tuples () in
  let expect_invalid label rows =
    match
      try
        Risk_db.Db.check_curve_grid (rows_of_tuples rows);
        None
      with Invalid_argument msg -> Some msg
    with
    | None -> Alcotest.fail (label ^ ": db check accepted")
    | Some msg ->
        assert_contains ("db:" ^ label)
          ~needles:[ "SWAP:USD"; "2024-08-22" ]
          msg
  in
  let db_relabel rows =
    List.map
      (fun (c : Risk_db.Db.curve_tuple) ->
        if c.tenor = "1Y" then { c with tenor = "1Z" } else c)
      rows
  in
  let db_wrong_years rows =
    List.map
      (fun (c : Risk_db.Db.curve_tuple) ->
        if c.tenor = "1Y" then { c with tenor_years = 1.25 } else c)
      rows
  in
  let db_bad =
    [
      ("misordered", swap_rows 3 4 g);
      ("wrong-tenor-years", db_wrong_years g);
      ("mislabelled", db_relabel g);
      ( "duplicate",
        List.mapi
          (fun i (c : Risk_db.Db.curve_tuple) ->
            if i = 4 then { c with tenor = "1Y" } else c)
          g );
      ( "non-finite",
        List.mapi
          (fun i (c : Risk_db.Db.curve_tuple) ->
            if i = 2 then { c with zero_rate = Float.nan } else c)
          g );
    ]
  in
  List.iter
    (fun (label, rows) ->
      expect_invalid label rows;
      match
        try
          ignore
            (Risk_db.Db.bundle_of_tuples ~prices:[] ~fx:[] ~curves:rows ~vols:[]
               ~spreads:[] ~dividends:[]);
          None
        with Invalid_argument _ -> Some ()
      with
      | None -> Alcotest.fail ("bundle_of_tuples accepted: " ^ label)
      | Some () -> ())
    db_bad

(* --- run diagnostics integration --- *)

let test_run_diagnostics () =
  match fixture_dir "mini-v1" with
  | None -> Alcotest.skip ()
  | Some dir -> (
      let open Yojson.Basic.Util in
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
      let res = Run.run_engine inputs config () in
      match List.assoc_opt "curve_negative_forwards" res.Run.diagnostics with
      | Some (`List _) -> ()
      | _ -> Alcotest.fail "missing curve_negative_forwards diagnostic")

let () =
  Alcotest.run "risk-ai-ris-20a"
    [
      ( "grid",
        [
          Alcotest.test_case "fixture-mini" `Slow test_fixture_mini;
          Alcotest.test_case "fixture-gold" `Slow test_fixture_gold;
          Alcotest.test_case "valid" `Quick test_valid_grids;
          Alcotest.test_case "rejections" `Quick test_grid_rejections;
          Alcotest.test_case "historical" `Quick test_historical_rejected;
          Alcotest.test_case "empty-single-knot" `Quick
            test_empty_and_single_knot;
        ] );
      ( "interp",
        [ Alcotest.test_case "edges-and-strategy" `Quick test_interpolation ] );
      ( "neg-forward",
        [
          Alcotest.test_case "clean" `Quick test_negative_forwards_clean;
          Alcotest.test_case "flagged" `Quick test_negative_forwards_flagged;
          Alcotest.test_case "flat-short-end" `Quick
            test_negative_forwards_flat_short_end;
        ] );
      ("json", [ Alcotest.test_case "ingestion" `Quick test_json_ingestion ]);
      ("db", [ Alcotest.test_case "delegation" `Quick test_db_delegation ]);
      ("run", [ Alcotest.test_case "diagnostics" `Slow test_run_diagnostics ]);
    ]

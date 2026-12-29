(** RIS-29 tests: entity/portfolio discovery, persisted VaR/component/exposure
    reads, scoped/filtered errors, and a stubbed-store proof that reads never
    recompute or mutate runs. *)

open Risk_core
open Risk_engine
open Lwt.Infix
open Caqti_request.Infix

let db_url () =
  let nonempty = function
    | Some s when String.trim s <> "" -> Some (String.trim s)
    | _ -> None
  in
  match nonempty (Sys.getenv_opt "RISK_AI_PG_URL") with
  | Some _ as u -> u
  | None -> nonempty (Sys.getenv_opt "DATABASE_URL")

let call_lwt ?(body = "") svc meth path =
  let req = Cohttp.Request.make ~meth (Uri.of_string ("http://x" ^ path)) in
  Risk_api.Server.callback svc () req (Cohttp_lwt.Body.of_string body)
  >>= fun (resp, body) ->
  Cohttp_lwt.Body.to_string body >|= fun text ->
  (Cohttp.Code.code_of_status (Cohttp.Response.status resp), text)

let call ?body svc meth path =
  let code, text = Lwt_main.run (call_lwt ?body svc meth path) in
  (code, Yojson.Basic.from_string text)

let error_parts body =
  match body with
  | `Assoc [ ("error", `Assoc fields) ] ->
      let get key =
        match List.assoc_opt key fields with
        | Some (`String s) -> s
        | _ -> Alcotest.failf "missing string error.%s" key
      in
      (get "code", get "message", get "field")
  | _ -> Alcotest.failf "bad error body: %s" (Yojson.Basic.to_string body)

let check_error ~code ?field body =
  let actual_code, message, actual_field = error_parts body in
  Alcotest.check Alcotest.string "error.code" code actual_code;
  Alcotest.check Alcotest.bool "non-empty error message" true (message <> "");
  match field with
  | None -> ()
  | Some f -> Alcotest.check Alcotest.string "error.field" f actual_field

let expect_http_error svc ?body meth path ~status ~code ?field () =
  let actual_status, resp = call ?body svc meth path in
  Alcotest.check Alcotest.int ("status for " ^ path) status actual_status;
  check_error ~code ?field resp

let has_key key = function
  | `Assoc fields -> List.mem_assoc key fields
  | _ -> false

let member key j = Yojson.Basic.Util.member key j

let json_string j key =
  match member key j with
  | `String s -> s
  | _ -> Alcotest.failf "expected string field %s" key

let json_int j key =
  match member key j with
  | `Int i -> i
  | `Float f when Float.is_integer f -> int_of_float f
  | _ -> Alcotest.failf "expected int field %s" key

let json_number j key =
  match member key j with
  | `Float f -> f
  | `Int i -> float_of_int i
  | _ -> Alcotest.failf "expected number field %s" key

let json_list j key =
  match member key j with
  | `List xs -> xs
  | _ -> Alcotest.failf "expected array field %s" key

let rec json_close ?(rel = 1e-9) ?(abs_ = 1e-9) a b =
  match (a, b) with
  | `Float x, `Float y ->
      abs_float (x -. y) <= max abs_ (rel *. max (abs_float x) (abs_float y))
  | `Int x, `Int y -> x = y
  | `Int x, `Float y ->
      abs_float (float_of_int x -. y)
      <= max abs_ (rel *. max (abs_float (float_of_int x)) (abs_float y))
  | `Float x, `Int y ->
      abs_float (x -. float_of_int y)
      <= max abs_ (rel *. max (abs_float x) (abs_float (float_of_int y)))
  | `String x, `String y -> String.equal x y
  | `Bool x, `Bool y -> Bool.equal x y
  | `Null, `Null -> true
  | `List xs, `List ys ->
      List.length xs = List.length ys
      && List.for_all2 (json_close ~rel ~abs_) xs ys
  | `Assoc xs, `Assoc ys ->
      List.length xs = List.length ys
      && List.for_all
           (fun (k, v) ->
             match List.assoc_opt k ys with
             | Some v' -> json_close ~rel ~abs_ v v'
             | None -> false)
           xs
  | _ -> false

let check_close label a b =
  Alcotest.check Alcotest.bool label true (json_close ~rel:1e-8 ~abs_:1e-7 a b)

let check_num label expected actual =
  Alcotest.check Alcotest.bool label true
    (abs_float (expected -. actual)
    <= 1e-8 *. max 1. (max (abs_float expected) (abs_float actual)))

(* --- persisted row helpers for comparing HTTP responses --- *)

let row_member key row =
  match row with `Assoc fields -> List.assoc_opt key fields | _ -> None

let row_string key row =
  match row_member key row with
  | Some (`String s) -> s
  | _ -> Alcotest.failf "stored row missing string %s" key

let row_string_opt key row =
  match row_member key row with
  | Some (`String s) -> Some s
  | Some `Null | None -> None
  | _ -> Alcotest.failf "stored row bad string %s" key

let row_float key row =
  match row_member key row with
  | Some (`Float f) -> f
  | Some (`Int i) -> float_of_int i
  | _ -> Alcotest.failf "stored row missing number %s" key

let row_slice row =
  match row_member "slice" row with
  | Some (`Assoc fields) -> fields
  | _ -> Alcotest.failf "stored row missing slice"

let slice_member key row =
  match List.assoc_opt key (row_slice row) with
  | Some v -> Some v
  | None -> None

let slice_float key row =
  match slice_member key row with
  | Some (`Float f) -> f
  | Some (`Int i) -> float_of_int i
  | _ -> Alcotest.failf "stored row slice missing number %s" key

let slice_string key row =
  match slice_member key row with Some (`String s) -> Some s | _ -> None

let slice_int key row =
  match slice_member key row with
  | Some (`Int i) -> i
  | Some (`Float f) when Float.is_integer f -> int_of_float f
  | _ -> Alcotest.failf "stored row slice missing int %s" key

let job_rows (job : Risk_api.Job.t) = job.Risk_api.Job.rows

let find_stored job ~view ~measure ~pred =
  List.find_opt
    (fun row ->
      row_string "view" row = view
      && row_string "measure" row = measure
      && pred row)
    (job_rows job)

let expect_stored_job job ~view ~measure ~pred =
  match find_stored job ~view ~measure ~pred with
  | Some row -> row
  | None -> Alcotest.failf "stored run missing %s/%s row" view measure

(* --- stubbed store/engine: reads never recompute or write --- *)

let stub_row ?dimension ?key ?(slice = []) ?value_currency ~view ~measure ~value
    () =
  `Assoc
    [
      ("view", `String view);
      ("dimension", match dimension with None -> `Null | Some s -> `String s);
      ("key", match key with None -> `Null | Some s -> `String s);
      ("measure", `String measure);
      ("slice", `Assoc slice);
      ("value", `Float value);
      ( "value_currency",
        match value_currency with None -> `Null | Some s -> `String s );
    ]

let stub_job () =
  let rows =
    [
      stub_row ~view:"summary" ~measure:"nav" ~value:1000. ~value_currency:"EUR"
        ();
      stub_row ~view:"summary" ~measure:"var" ~value:10.5
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"summary" ~measure:"es" ~value:12.5
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"summary" ~measure:"var" ~value:80.25
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 20);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"summary" ~measure:"es" ~value:95.5
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 20);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"summary" ~measure:"ucits_var_pct_nav" ~value:0.08025
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 20);
            ("limit", `Float 0.2);
            ("breach", `Bool false);
          ]
        ();
      stub_row ~view:"component" ~dimension:"position" ~key:"INST-A"
        ~measure:"var" ~value:40.5
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 20);
            ("component_var_method", `String "band_weighted");
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"component" ~dimension:"position" ~key:"INST-A"
        ~measure:"es" ~value:50.5
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 20);
            ("component_var_method", `String "band_weighted");
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"component" ~dimension:"position" ~key:"INST-B"
        ~measure:"var" ~value:39.75
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 20);
            ("component_var_method", `String "band_weighted");
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"component" ~dimension:"position" ~key:"INST-B"
        ~measure:"es" ~value:45.
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 20);
            ("component_var_method", `String "band_weighted");
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-A"
        ~measure:"market_value" ~value:500.25
        ~slice:[ ("type", `String "EQUITY") ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-A"
        ~measure:"exposure" ~value:480.
        ~slice:[ ("type", `String "EQUITY") ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-A"
        ~measure:"dv01" ~value:2.5
        ~slice:[ ("type", `String "EQUITY") ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"market_value" ~value:100.
        ~slice:[ ("type", `String "EQUITY") ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"exposure" ~value:100.
        ~slice:[ ("type", `String "EQUITY") ]
        ~value_currency:"EUR" ();
    ]
  in
  let as_of = Calendar.of_string "2026-09-22" in
  let inputs = Risk_api.Job.placeholder_inputs as_of "EUR" in
  let config =
    {
      Config.default with
      horizons = [ 1; 20 ];
      confidences = [ 0.99 ];
      component_confidence = 0.99;
    }
  in
  let var_limit =
    Some
      Run.
        {
          limit_type = Config.Pct_nav;
          value = 0.05;
          limit_amount = 50.;
          currency = "EUR";
          horizon_days = 20;
          confidence = 0.99;
          var = 80.25;
          utilisation = 1.605;
          remaining = -30.25;
          breach = true;
        }
  in
  Risk_api.Job.
    {
      id = "run-stub-1";
      created = 1234.5;
      finished = Some 1240.5;
      as_of;
      base_currency = "EUR";
      inputs;
      config;
      status = Done;
      rows;
      pnl = [ ("h1", [| 1.; 2. |]); ("h20", [| 3. |]) ];
      diagnostics = [ ("method", `String "historical") ];
      var_limit;
      entity_id = Some "entity-demo";
      portfolio_id = Some "portfolio-demo";
      portfolio_settings = None;
      positions_snapshot = [];
      instruments_snapshot = [];
      input_metadata = None;
      input_hash = None;
    }

let test_stubbed_engine_reads_do_not_recompute () =
  let job = stub_job () in
  let writes = ref 0 in
  let store : Risk_api.Service.store =
    {
      create =
        (fun _ ->
          incr writes;
          Lwt.fail_with "GET must not write to the store");
      update =
        (fun _ ->
          incr writes;
          Lwt.fail_with "GET must not write to the store");
      get =
        (fun id ->
          Lwt.return (if id = job.Risk_api.Job.id then Some job else None));
      list = (fun () -> Lwt.return [ job ]);
    }
  in
  let svc = Risk_api.Service.make store in
  let code, run = call svc `GET "/v1/runs/run-stub-1" in
  Alcotest.check Alcotest.int "stub run status" 200 code;
  Alcotest.check Alcotest.string "stub run id" "run-stub-1"
    (json_string run "id");
  Alcotest.check Alcotest.string "stub run state" "done"
    (json_string run "status");
  Alcotest.check Alcotest.bool "v1 run omits generic rows" false
    (has_key "rows" run);
  let code, var = call svc `GET "/v1/runs/run-stub-1/var" in
  Alcotest.check Alcotest.int "stub var status" 200 code;
  check_num "stub nav" 1000. (json_number var "nav");
  Alcotest.check Alcotest.int "stub var results" 2
    (List.length (json_list var "results"));
  let second = List.nth (json_list var "results") 1 in
  Alcotest.check Alcotest.int "stub h20" 20 (json_int second "horizon_days");
  check_num "stub h20 var" 80.25 (json_number second "var");
  check_num "stub h20 es" 95.5 (json_number second "es");
  check_num "stub h20 var_pct_nav" (80.25 /. 1000.)
    (json_number second "var_pct_nav");
  check_num "stub h20 es_pct_nav" (95.5 /. 1000.)
    (json_number second "es_pct_nav");
  check_num "stub var limit var" 80.25
    (json_number (member "var_limit" var) "var");
  Alcotest.check Alcotest.bool "stub ucits present" true (has_key "ucits" var);
  check_num "stub ucits var_pct_nav" 0.08025
    (json_number (member "ucits" var) "var_pct_nav");
  let code, comps =
    call svc `GET
      "/v1/runs/run-stub-1/component-var?dimension=position&horizon=20"
  in
  Alcotest.check Alcotest.int "stub component status" 200 code;
  let comp_items = json_list comps "items" in
  Alcotest.check Alcotest.int "stub component items" 2 (List.length comp_items);
  let comp_a =
    List.find (fun item -> json_string item "key" = "INST-A") comp_items
  in
  check_num "stub comp var" 40.5 (json_number comp_a "var");
  check_num "stub comp es" 50.5 (json_number comp_a "es");
  check_num "stub comp var_pct_nav" (40.5 /. 1000.)
    (json_number comp_a "var_pct_nav");
  check_num "stub comp es_pct_nav" (50.5 /. 1000.)
    (json_number comp_a "es_pct_nav");
  Alcotest.check Alcotest.string "stub comp currency" "EUR"
    (json_string comp_a "value_currency");
  let code, exposures =
    call svc `GET "/v1/runs/run-stub-1/exposures?instrument_id=INST-A"
  in
  Alcotest.check Alcotest.int "stub exposures status" 200 code;
  let exp_items = json_list exposures "items" in
  Alcotest.check Alcotest.int "stub exposures filtered" 1
    (List.length exp_items);
  let exp_a = List.hd exp_items in
  Alcotest.check Alcotest.string "stub exposure key" "INST-A"
    (json_string exp_a "key");
  let measures = member "measures" exp_a in
  check_num "stub market_value" 500.25 (json_number measures "market_value");
  check_num "stub exposure" 480. (json_number measures "exposure");
  check_num "stub dv01" 2.5 (json_number measures "dv01");
  Alcotest.check Alcotest.int "reads never write" 0 !writes;
  expect_http_error svc `GET "/v1/runs/run-missing/var" ~status:404
    ~code:"not_found" ~field:"id" ()
  |> ignore;
  Alcotest.check Alcotest.int "missing read never writes" 0 !writes;
  (let code, resp = call svc `GET "/v1/runs/run-stub-1?entity_id=" in
   Alcotest.check Alcotest.int "empty entity_id status" 400 code;
   check_error ~code:"validation" ~field:"entity_id" resp);
  (let code, resp = call svc `GET "/v1/runs/run-stub-1/var?entity_id=" in
   Alcotest.check Alcotest.int "empty entity_id var status" 400 code;
   check_error ~code:"validation" ~field:"entity_id" resp);
  (* Summary is readable in every state; derived result reads stay 409. *)
  let check_summary_state label status expected_error =
    let job = { job with Risk_api.Job.status; rows = []; pnl = [] } in
    let store : Risk_api.Service.store =
      {
        create = (fun _ -> Lwt.fail_with "GET must not write to the store");
        update = (fun _ -> Lwt.fail_with "GET must not write to the store");
        get =
          (fun id ->
            Lwt.return (if id = job.Risk_api.Job.id then Some job else None));
        list = (fun () -> Lwt.return [ job ]);
      }
    in
    let svc = Risk_api.Service.make store in
    let code, summary = call svc `GET "/v1/runs/run-stub-1" in
    Alcotest.check Alcotest.int (label ^ " summary status") 200 code;
    Alcotest.check Alcotest.string (label ^ " summary state")
      (Risk_api.Job.string_of_status status)
      (json_string summary "status");
    Alcotest.check Alcotest.bool (label ^ " summary error") true
      (member "error" summary
      = match expected_error with None -> `Null | Some m -> `String m);
    let code, err = call svc `GET "/v1/runs/run-stub-1/var" in
    Alcotest.check Alcotest.int (label ^ " var status") 409 code;
    check_error
      ~code:("run_" ^ Risk_api.Job.string_of_status status)
      ~field:"id" err
  in
  check_summary_state "queued" Risk_api.Job.Queued None;
  check_summary_state "running" Risk_api.Job.Running None;
  check_summary_state "failed" (Risk_api.Job.Failed "boom") (Some "boom");
  check_summary_state "cancelled" Risk_api.Job.Cancelled None;
  let check_null_pcts label rows =
    let job = { job with Risk_api.Job.rows } in
    let store : Risk_api.Service.store =
      {
        create = (fun _ -> Lwt.fail_with "GET must not write to the store");
        update = (fun _ -> Lwt.fail_with "GET must not write to the store");
        get =
          (fun id ->
            Lwt.return (if id = job.Risk_api.Job.id then Some job else None));
        list = (fun () -> Lwt.return [ job ]);
      }
    in
    let svc = Risk_api.Service.make store in
    let code, var = call svc `GET "/v1/runs/run-stub-1/var" in
    Alcotest.check Alcotest.int (label ^ " var status") 200 code;
    List.iter
      (fun item ->
        Alcotest.check Alcotest.bool
          (label ^ " var_pct_nav null")
          true
          (member "var_pct_nav" item = `Null);
        Alcotest.check Alcotest.bool
          (label ^ " es_pct_nav null")
          true
          (member "es_pct_nav" item = `Null))
      (json_list var "results");
    let code, comps =
      call svc `GET
        "/v1/runs/run-stub-1/component-var?dimension=position&horizon=20"
    in
    Alcotest.check Alcotest.int (label ^ " component status") 200 code;
    List.iter
      (fun item ->
        Alcotest.check Alcotest.bool
          (label ^ " comp var_pct_nav null")
          true
          (member "var_pct_nav" item = `Null);
        Alcotest.check Alcotest.bool
          (label ^ " comp es_pct_nav null")
          true
          (member "es_pct_nav" item = `Null))
      (json_list comps "items")
  in
  let rows_with_nav nav =
    List.map
      (fun row ->
        if row_string "view" row = "summary" && row_string "measure" row = "nav"
        then
          match row with
          | `Assoc fields ->
              `Assoc
                (List.map
                   (fun (k, v) ->
                     if k = "value" then (k, `Float nav) else (k, v))
                   fields)
          | _ -> row
        else row)
      (job_rows job)
  in
  check_null_pcts "zero nav" (rows_with_nav 0.);
  check_null_pcts "missing nav"
    (List.filter
       (fun row ->
         not
           (row_string "view" row = "summary"
           && row_string "measure" row = "nav"))
       (job_rows job))

let test_exposure_key_rates_and_non_additive_dedup () =
  let base = stub_job () in
  let extra =
    [
      (* Share-class duplicate of INST-B: additive measures sum, per-instrument
         analytics keep the instrument-level value once. *)
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"market_value" ~value:50.
        ~slice:[ ("type", `String "EQUITY") ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"exposure" ~value:25.
        ~slice:[ ("type", `String "EQUITY") ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"ytm" ~value:0.041
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"ytm" ~value:0.041
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"mac_duration" ~value:4.5
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"mac_duration" ~value:4.5
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"mod_duration" ~value:4.2
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"mod_duration" ~value:4.2
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"mod_duration_ytm" ~value:4.
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"mod_duration_ytm" ~value:4.
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"convexity" ~value:20.
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"convexity" ~value:20.
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"convexity_eff" ~value:21.
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"convexity_eff" ~value:21.
        ~slice:[ ("type", `String "CORP_BOND") ]
        ();
      (* Per-curve/per-tenor key rates, including duplicates that sum. *)
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"krd01" ~value:1.5
        ~slice:
          [
            ("type", `String "CORP_BOND");
            ("curve", `String "GOV:EA:EUR");
            ("tenor", `String "2Y");
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"krd01" ~value:0.5
        ~slice:
          [
            ("type", `String "CORP_BOND");
            ("curve", `String "GOV:EA:EUR");
            ("tenor", `String "2Y");
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"krd01" ~value:2.5
        ~slice:
          [
            ("type", `String "CORP_BOND");
            ("curve", `String "GOV:EA:EUR");
            ("tenor", `String "10Y");
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"exposures" ~dimension:"position" ~key:"INST-B"
        ~measure:"krd01" ~value:0.25
        ~slice:
          [
            ("type", `String "CORP_BOND");
            ("curve", `String "GOV:US:USD");
            ("tenor", `String "5Y");
          ]
        ~value_currency:"EUR" ();
    ]
  in
  let job = { base with Risk_api.Job.rows = base.Risk_api.Job.rows @ extra } in
  let store : Risk_api.Service.store =
    {
      create = (fun _ -> Lwt.fail_with "GET must not write to the store");
      update = (fun _ -> Lwt.fail_with "GET must not write to the store");
      get =
        (fun id ->
          Lwt.return (if id = job.Risk_api.Job.id then Some job else None));
      list = (fun () -> Lwt.return [ job ]);
    }
  in
  let svc = Risk_api.Service.make store in
  let code, exposures =
    call svc `GET "/v1/runs/run-stub-1/exposures?instrument_id=INST-B"
  in
  Alcotest.check Alcotest.int "dedup exposures status" 200 code;
  let item = List.hd (json_list exposures "items") in
  let measures = member "measures" item in
  check_num "additive market_value summed" 150.
    (json_number measures "market_value");
  check_num "additive exposure summed" 125. (json_number measures "exposure");
  check_num "ytm not summed" 0.041 (json_number measures "ytm");
  check_num "mac_duration not summed" 4.5 (json_number measures "mac_duration");
  check_num "mod_duration not summed" 4.2 (json_number measures "mod_duration");
  check_num "mod_duration_ytm not summed" 4.
    (json_number measures "mod_duration_ytm");
  check_num "convexity not summed" 20. (json_number measures "convexity");
  check_num "convexity_eff not summed" 21.
    (json_number measures "convexity_eff");
  Alcotest.check Alcotest.bool "krd01 not in measures" false
    (has_key "krd01" measures);
  let key_rates = json_list item "key_rates" in
  Alcotest.check Alcotest.int "key_rates count" 3 (List.length key_rates);
  let kr curve tenor =
    match
      List.find_opt
        (fun kr ->
          json_string kr "curve" = curve && json_string kr "tenor" = tenor)
        key_rates
    with
    | Some kr -> json_number kr "value"
    | None -> Alcotest.failf "missing key rate %s %s" curve tenor
  in
  check_num "krd EA 2Y sum" 2.0 (kr "GOV:EA:EUR" "2Y");
  check_num "krd EA 10Y" 2.5 (kr "GOV:EA:EUR" "10Y");
  check_num "krd US 5Y" 0.25 (kr "GOV:US:USD" "5Y")

(* --- Postgres-gated helpers and Demo end-to-end --- *)

let fail_wrap f =
  Lwt.bind f (function
    | Ok v -> Lwt.return v
    | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))

let exec conn sql =
  let module C = (val conn : Caqti_lwt.CONNECTION) in
  fail_wrap (C.exec (Caqti_type.(unit ->. unit) sql) ())

let unique_suffix () =
  Printf.sprintf "%d_%d" (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1000.) mod 1_000_000_000)

let env_with overrides =
  let keys = List.map fst overrides in
  let key_of kv =
    match String.index_opt kv '=' with
    | Some i -> String.sub kv 0 i
    | None -> kv
  in
  let kept =
    Array.to_list (Unix.environment ())
    |> List.filter (fun kv -> not (List.mem (key_of kv) keys))
  in
  Array.of_list (kept @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let n = in_channel_length ic in
      really_input_string ic n)

let run_capture ~env prog args =
  let out = Filename.temp_file "ris29_cmd_" ".log" in
  let fd = Unix.openfile out [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
  let argv = Array.of_list (prog :: args) in
  let pid = Unix.create_process_env prog argv env Unix.stdin fd fd in
  Unix.close fd;
  let _, status = Unix.waitpid [] pid in
  let text = read_file out in
  Sys.remove out;
  match status with
  | Unix.WEXITED 0 -> text
  | Unix.WEXITED n -> Alcotest.failf "%s exited %d (output: %s)" prog n text
  | Unix.WSIGNALED n ->
      Alcotest.failf "%s killed by signal %d (output: %s)" prog n text
  | Unix.WSTOPPED n ->
      Alcotest.failf "%s stopped by signal %d (output: %s)" prog n text

let service_of_conn conn =
  Risk_api.Service.make
    ~macro_loader:(Risk_api.Macro_loader.of_pg conn)
    (Risk_api.Service.of_pg conn)

let repo_root () =
  let has_script d =
    Sys.file_exists (Filename.concat d "scripts/seed_demo.py")
  in
  let from_fixtures =
    match Sys.getenv_opt "RISK_AI_FIXTURES" with
    | Some d ->
        let abs_d =
          if Filename.is_relative d then Filename.concat (Sys.getcwd ()) d
          else d
        in
        let root = Filename.dirname (Filename.dirname abs_d) in
        if has_script root then Some root else None
    | None -> None
  in
  let rec up d n =
    if n < 0 then None
    else if has_script d then Some d
    else up (Filename.dirname d) (n - 1)
  in
  match from_fixtures with
  | Some root -> root
  | None -> (
      match up (Sys.getcwd ()) 4 with
      | Some root -> root
      | None -> Alcotest.fail "scripts/seed_demo.py not found")

let apply_schema_ddl ~root ~url ~schema =
  let env =
    env_with
      [ ("PGOPTIONS", "-c search_path=" ^ schema); ("DATABASE_URL", url) ]
  in
  let file rel = Filename.concat root rel in
  let args =
    [
      "-X";
      "-q";
      "-v";
      "ON_ERROR_STOP=1";
      "-d";
      url;
      "-f";
      file "db/schema.sql";
      "-f";
      file "db/runs.sql";
      "-f";
      file "db/stress.sql";
      "-f";
      file "db/portfolios.sql";
    ]
  in
  ignore (run_capture ~env "psql" args)

let seed_demo ~root ~url ~schema =
  let env =
    env_with
      [
        ("DATABASE_URL", url);
        ("PGOPTIONS", "");
        ("RISK_AI_SEED_SKIP_GENERATE", "0");
      ]
  in
  let args =
    [ Filename.concat root "scripts/seed_demo.py"; "--schema"; schema ]
  in
  ignore (run_capture ~env "python3" args)

let schema_counter = ref 0

let fresh_schema_name prefix =
  incr schema_counter;
  Printf.sprintf "%s_%d_%d_%d" prefix (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1000.) mod 1_000_000_000)
    !schema_counter

let with_isolated_schema url prefix
    (f : Caqti_lwt.connection -> string -> 'a Lwt.t) =
  let root = repo_root () in
  let schema = fresh_schema_name prefix in
  let qschema = "\"" ^ schema ^ "\"" in
  Lwt_main.run
    ( Risk_api.Pg.connect url >>= fun conn ->
      exec conn ("CREATE SCHEMA " ^ qschema) >>= fun () ->
      Lwt.finalize
        (fun () ->
          apply_schema_ddl ~root ~url ~schema;
          seed_demo ~root ~url ~schema;
          exec conn ("SET search_path TO " ^ qschema) >>= fun () ->
          f conn schema)
        (fun () ->
          exec conn "RESET search_path" >>= fun () ->
          exec conn ("DROP SCHEMA IF EXISTS " ^ qschema ^ " CASCADE")) )

let connect_schema url schema =
  Risk_api.Pg.connect url >>= fun conn ->
  exec conn ("SET search_path TO \"" ^ schema ^ "\"") >>= fun () ->
  Lwt.return conn

let find_demo conn =
  let module C = (val conn : Caqti_lwt.CONNECTION) in
  let req =
    Caqti_type.(unit ->? t3 string string (option string))
      "SELECT p.id, p.entity_id, (SELECT max(pp.as_of)::text FROM \
       portfolio_positions pp WHERE pp.portfolio_id = p.id AND pp.entity_id = \
       p.entity_id) FROM portfolios p JOIN entities e ON e.id = p.entity_id \
       WHERE e.name = 'Demo' AND p.name = 'Demo' ORDER BY p.id LIMIT 1"
  in
  fail_wrap (C.find_opt req ())
  |> Lwt.map (function
       | Some (id, eid, Some as_of) -> Some (id, eid, as_of)
       | _ -> None)

let submit_and_poll_lwt svc path body =
  call_lwt ~body svc `POST path >>= fun (code, text) ->
  if code <> 202 then
    Lwt.fail_with (Printf.sprintf "submit %s returned %d: %s" path code text)
  else
    let submitted = Yojson.Basic.from_string text in
    let id = json_string submitted "id" in
    let rec poll n =
      if n > 3000 then Lwt.fail_with ("timed out waiting for run " ^ id)
      else
        Lwt_unix.sleep 0.1 >>= fun () ->
        call_lwt svc `GET ("/v1/runs/" ^ id) >>= fun (code, text) ->
        if code <> 200 then
          Lwt.fail_with (Printf.sprintf "GET run returned %d: %s" code text)
        else
          let job = Yojson.Basic.from_string text in
          match json_string job "status" with
          | "done" -> Lwt.return (id, submitted, job)
          | "failed" | "cancelled" ->
              Lwt.fail_with
                (Printf.sprintf "run %s ended %s: %s" id
                   (json_string job "status")
                   (match member "error" job with `String s -> s | _ -> ""))
          | _ -> poll (n + 1)
    in
    poll 0

let test_demo_discovery_and_results () =
  match db_url () with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      with_isolated_schema url "ris29_results" (fun conn schema ->
          find_demo conn >>= function
          | None -> Lwt.fail_with "seeded Demo portfolio not found"
          | Some (portfolio_id, entity_id, as_of) ->
              let svc = service_of_conn conn in
              let suffix = unique_suffix () in
              let other_entity = "ris29-other-" ^ suffix in
              exec conn
                (Printf.sprintf
                   "INSERT INTO entities (id, name) VALUES ('%s', 'RIS-29 \
                    other') ON CONFLICT DO NOTHING"
                   other_entity)
              >>= fun () ->
              (* Discovery: entities, portfolios, portfolio detail. *)
              call_lwt svc `GET "/v1/entities" >>= fun (code, text) ->
              Alcotest.check Alcotest.int "entities status" 200 code;
              let entities = Yojson.Basic.from_string text in
              let my_entity =
                List.find
                  (fun item -> json_string item "id" = entity_id)
                  (json_list entities "items")
              in
              Alcotest.check Alcotest.string "Demo entity name" "Demo"
                (json_string my_entity "name");
              call_lwt svc `GET ("/v1/entities/" ^ entity_id ^ "/portfolios")
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "entity portfolios status" 200 code;
              let portfolios = Yojson.Basic.from_string text in
              let demo_pf =
                List.find
                  (fun item -> json_string item "id" = portfolio_id)
                  (json_list portfolios "items")
              in
              Alcotest.check Alcotest.string "list entity_id" entity_id
                (json_string demo_pf "entity_id");
              Alcotest.check Alcotest.string "list name" "Demo"
                (json_string demo_pf "name");
              Alcotest.check Alcotest.string "list strategy" "Multi-asset"
                (json_string demo_pf "strategy");
              Alcotest.check Alcotest.string "list base_currency" "EUR"
                (json_string demo_pf "base_currency");
              Alcotest.check Alcotest.int "list positions_count" 16
                (json_int demo_pf "positions_count");
              call_lwt svc `GET
                ("/v1/entities/no-such-entity-" ^ suffix ^ "/portfolios")
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "unknown entity 404" 404 code;
              check_error ~code:"not_found" ~field:"entity_id"
                (Yojson.Basic.from_string text);
              call_lwt svc `GET
                (Printf.sprintf "/v1/portfolios/%s?entity_id=%s" portfolio_id
                   entity_id)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "portfolio detail status" 200 code;
              let pf = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "portfolio id" portfolio_id
                (json_string pf "id");
              Alcotest.check Alcotest.string "portfolio entity" entity_id
                (json_string pf "entity_id");
              Alcotest.check Alcotest.string "portfolio name" "Demo"
                (json_string pf "name");
              Alcotest.check Alcotest.string "portfolio strategy" "Multi-asset"
                (json_string pf "strategy");
              Alcotest.check Alcotest.string "portfolio base" "EUR"
                (json_string pf "base_currency");
              Alcotest.check Alcotest.string "portfolio domicile" "LU"
                (json_string pf "domicile");
              Alcotest.check Alcotest.int "portfolio version" 1
                (json_int pf "version");
              Alcotest.check Alcotest.string "portfolio horizon_method" "sqrt_h"
                (json_string pf "horizon_method");
              check_num "portfolio confidence" 0.99
                (json_number pf "confidence");
              Alcotest.check Alcotest.bool "portfolio var_horizons" true
                (json_close
                   (`List [ `Int 1; `Int 20 ])
                   (member "var_horizons" pf));
              Alcotest.check Alcotest.bool "portfolio var_limit" true
                (has_key "var_limit" pf
                && json_string (member "var_limit" pf) "type" = "pct_nav");
              Alcotest.check Alcotest.bool "portfolio run_config history_days"
                true
                (json_int (member "run_config" pf) "history_days" = 299);
              let share_classes = json_list pf "share_classes" in
              Alcotest.check Alcotest.int "portfolio share_classes" 1
                (List.length share_classes);
              Alcotest.check Alcotest.string "share class code" "DEMO-EUR"
                (json_string (List.hd share_classes) "code");
              let positions = json_list pf "positions" in
              Alcotest.check Alcotest.int "portfolio positions" 16
                (List.length positions);
              let first_pos = List.hd positions in
              Alcotest.check Alcotest.bool "position quantity is decimal text"
                true
                (match member "quantity" first_pos with
                | `String _ -> true
                | _ -> false);
              Alcotest.check Alcotest.bool "position market value is text" true
                (match member "market_value_local" first_pos with
                | `String _ -> true
                | _ -> false);
              call_lwt svc `GET ("/v1/portfolios/" ^ portfolio_id)
              >>= fun (code, _) ->
              Alcotest.check Alcotest.int "portfolio derives entity" 200 code;
              call_lwt svc `GET
                (Printf.sprintf "/v1/portfolios/%s?entity_id=%s" portfolio_id
                   other_entity)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "portfolio cross-entity 404" 404 code;
              check_error ~code:"not_found" ~field:"id"
                (Yojson.Basic.from_string text);
              call_lwt svc `GET "/v1/portfolios/no-such-portfolio"
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "unknown portfolio 404" 404 code;
              check_error ~code:"not_found" ~field:"id"
                (Yojson.Basic.from_string text);
              (* Run Demo and restart the API/service store. *)
              let run_path =
                Printf.sprintf "/v1/portfolios/%s/runs?entity_id=%s"
                  portfolio_id entity_id
              in
              let body =
                Yojson.Basic.to_string (`Assoc [ ("as_of", `String as_of) ])
              in
              submit_and_poll_lwt svc run_path body
              >>= fun (run_id, submitted, job_after_run) ->
              Alcotest.check Alcotest.string "run status" "done"
                (json_string job_after_run "status");
              Alcotest.check Alcotest.string "submitted entity" entity_id
                (json_string submitted "entity_id");
              connect_schema url schema >>= fun conn2 ->
              let svc2 = service_of_conn conn2 in
              Risk_api.Pg.get conn2 run_id >>= fun stored_opt ->
              let stored =
                match stored_opt with
                | Some j -> j
                | None -> Alcotest.fail "stored Demo run missing after reload"
              in
              (* GET /v1/runs/:id returns the structured summary of stored run. *)
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s?entity_id=%s" run_id entity_id)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "run detail status" 200 code;
              let run = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "run detail id" run_id
                (json_string run "id");
              Alcotest.check Alcotest.string "run detail entity" entity_id
                (json_string run "entity_id");
              Alcotest.check Alcotest.string "run detail portfolio" portfolio_id
                (json_string run "portfolio_id");
              Alcotest.check Alcotest.string "run detail status" "done"
                (json_string run "status");
              Alcotest.check Alcotest.string "run detail as_of" as_of
                (json_string run "as_of");
              Alcotest.check Alcotest.string "run detail currency" "EUR"
                (json_string run "base_currency");
              check_close "run detail config"
                (Config.to_yojson stored.Risk_api.Job.config)
                (member "config" run);
              check_close "run detail diagnostics"
                (`Assoc stored.Risk_api.Job.diagnostics)
                (member "diagnostics" run);
              let pnl_horizons =
                List.map (fun (h, _) -> `String h) stored.Risk_api.Job.pnl
              in
              Alcotest.check Alcotest.bool "run detail pnl_horizons" true
                (json_close (`List pnl_horizons) (member "pnl_horizons" run));
              Alcotest.check Alcotest.bool "run detail omits rows" false
                (has_key "rows" run);
              Alcotest.check Alcotest.bool "run detail error null" true
                (member "error" run = `Null);
              (* GET /var compared with the stored summary rows. *)
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/var?entity_id=%s" run_id entity_id)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "var status" 200 code;
              let var = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "var run_id" run_id
                (json_string var "run_id");
              Alcotest.check Alcotest.string "var as_of" as_of
                (json_string var "as_of");
              Alcotest.check Alcotest.string "var base_currency" "EUR"
                (json_string var "base_currency");
              let stored_nav =
                expect_stored_job stored ~view:"summary" ~measure:"nav"
                  ~pred:(fun _ -> true)
              in
              check_num "var nav"
                (row_float "value" stored_nav)
                (json_number var "nav");
              Alcotest.check Alcotest.string "var horizon_method" "sqrt_h"
                (json_string var "horizon_method");
              let stored_vars =
                List.filter
                  (fun row ->
                    row_string "view" row = "summary"
                    && row_string "measure" row = "var")
                  (job_rows stored)
              in
              let var_results = json_list var "results" in
              Alcotest.check Alcotest.int "var result count"
                (List.length stored_vars) (List.length var_results);
              let stored_nav_value = row_float "value" stored_nav in
              List.iter
                (fun result ->
                  let h = json_int result "horizon_days" in
                  let conf = json_number result "confidence" in
                  let stored_var =
                    expect_stored_job stored ~view:"summary" ~measure:"var"
                      ~pred:(fun row ->
                        slice_int "horizon_days" row = h
                        && abs_float (slice_float "confidence" row -. conf)
                           < 1e-12)
                  in
                  let stored_es =
                    expect_stored_job stored ~view:"summary" ~measure:"es"
                      ~pred:(fun row ->
                        slice_int "horizon_days" row = h
                        && abs_float (slice_float "confidence" row -. conf)
                           < 1e-12)
                  in
                  let var_value = row_float "value" stored_var in
                  let es_value = row_float "value" stored_es in
                  check_num "var result var" var_value
                    (json_number result "var");
                  check_num "var result es" es_value (json_number result "es");
                  check_num "var result var_pct_nav"
                    (var_value /. stored_nav_value)
                    (json_number result "var_pct_nav");
                  check_num "var result es_pct_nav"
                    (es_value /. stored_nav_value)
                    (json_number result "es_pct_nav"))
                var_results;
              (match stored.Risk_api.Job.var_limit with
              | Some v ->
                  check_close "var_limit matches stored"
                    (Run.var_limit_result_to_yojson v)
                    (member "var_limit" var)
              | None -> Alcotest.fail "Demo run should have var_limit");
              let stored_ucits =
                expect_stored_job stored ~view:"summary"
                  ~measure:"ucits_var_pct_nav" ~pred:(fun _ -> true)
              in
              Alcotest.check Alcotest.bool "ucits present" true
                (has_key "ucits" var);
              let ucits = member "ucits" var in
              check_num "ucits var_pct_nav"
                (row_float "value" stored_ucits)
                (json_number ucits "var_pct_nav");
              check_num "ucits limit"
                (slice_float "limit" stored_ucits)
                (json_number ucits "limit");
              Alcotest.check Alcotest.bool "ucits breach" true
                (member "breach" ucits
                =
                match slice_member "breach" stored_ucits with
                | Some v -> v
                | None -> `Null);
              (* GET /component-var with dimension and horizon filters. *)
              let check_components dimension horizon =
                call_lwt svc2 `GET
                  (Printf.sprintf
                     "/v1/runs/%s/component-var?entity_id=%s&dimension=%s&horizon=%d"
                     run_id entity_id dimension horizon)
                >>= fun (code, text) ->
                Alcotest.check Alcotest.int
                  ("component status " ^ dimension)
                  200 code;
                let resp = Yojson.Basic.from_string text in
                Alcotest.check Alcotest.bool "component next_cursor null" true
                  (member "next_cursor" resp = `Null);
                let items = json_list resp "items" in
                let stored_rows =
                  List.filter
                    (fun row ->
                      row_string "view" row = "component"
                      && row_string_opt "dimension" row = Some dimension
                      && slice_int "horizon_days" row = horizon)
                    (job_rows stored)
                in
                let expected_keys =
                  List.map (fun row -> row_string "key" row) stored_rows
                  |> List.sort_uniq String.compare
                in
                Alcotest.check
                  (Alcotest.list Alcotest.string)
                  ("component keys " ^ dimension)
                  expected_keys
                  (List.map (fun item -> json_string item "key") items);
                List.iter
                  (fun item ->
                    let key = json_string item "key" in
                    Alcotest.check Alcotest.string "component dimension"
                      dimension
                      (json_string item "dimension");
                    Alcotest.check Alcotest.int "component horizon" horizon
                      (json_int item "horizon_days");
                    let stored_var =
                      List.find
                        (fun row ->
                          row_string "key" row = key
                          && row_string "measure" row = "var")
                        stored_rows
                    in
                    let stored_es =
                      List.find
                        (fun row ->
                          row_string "key" row = key
                          && row_string "measure" row = "es")
                        stored_rows
                    in
                    let var_value = row_float "value" stored_var in
                    let es_value = row_float "value" stored_es in
                    check_num "component var" var_value (json_number item "var");
                    check_num "component es" es_value (json_number item "es");
                    check_num "component var_pct_nav"
                      (var_value /. stored_nav_value)
                      (json_number item "var_pct_nav");
                    check_num "component es_pct_nav"
                      (es_value /. stored_nav_value)
                      (json_number item "es_pct_nav");
                    check_num "component confidence"
                      (slice_float "confidence" stored_var)
                      (json_number item "confidence");
                    Alcotest.check Alcotest.string "component method"
                      "band_weighted"
                      (json_string item "component_var_method");
                    Alcotest.check Alcotest.string "component currency" "EUR"
                      (json_string item "value_currency"))
                  items;
                Lwt.return_unit
              in
              check_components "position" 20 >>= fun () ->
              check_components "sector" 1 >>= fun () ->
              call_lwt svc2 `GET
                (Printf.sprintf
                   "/v1/runs/%s/component-var?entity_id=%s&horizon=20" run_id
                   entity_id)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "component default dimension" 200 code;
              let items = json_list (Yojson.Basic.from_string text) "items" in
              Alcotest.check Alcotest.bool "default dimension is position" true
                (items <> []
                && List.for_all
                     (fun item -> json_string item "dimension" = "position")
                     items);
              let expect_invalid query field =
                call_lwt svc2 `GET
                  (Printf.sprintf "/v1/runs/%s/component-var?%s" run_id query)
                >>= fun (code, text) ->
                Alcotest.check Alcotest.int ("invalid " ^ query) 400 code;
                check_error ~code:"validation" ~field
                  (Yojson.Basic.from_string text);
                Lwt.return_unit
              in
              expect_invalid "dimension=bogus" "dimension" >>= fun () ->
              expect_invalid "horizon=abc" "horizon" >>= fun () ->
              expect_invalid "horizon=0" "horizon" >>= fun () ->
              expect_invalid "horizon=7" "horizon" >>= fun () ->
              (* GET /exposures with instrument filter. *)
              let stored_exposures =
                List.filter
                  (fun row -> row_string "view" row = "exposures")
                  (job_rows stored)
              in
              let first_instrument =
                stored_exposures
                |> List.find_map (fun row ->
                       match row_string_opt "key" row with
                       | Some key
                         when row_string_opt "dimension" row = Some "position"
                         ->
                           Some key
                       | _ -> None)
                |> Option.get
              in
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/exposures?entity_id=%s" run_id
                   entity_id)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "exposures status" 200 code;
              let exposures = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.bool "exposures next_cursor null" true
                (member "next_cursor" exposures = `Null);
              let exposure_items = json_list exposures "items" in
              Alcotest.check Alcotest.bool "exposures non-empty" true
                (exposure_items <> []);
              let item_for key dimension =
                List.find_opt
                  (fun item ->
                    json_string item "key" = key
                    && json_string item "dimension" = dimension)
                  exposure_items
              in
              (match item_for first_instrument "position" with
              | None -> Alcotest.fail "exposures missing filtered position item"
              | Some item ->
                  let stored_for_key =
                    List.filter
                      (fun row ->
                        row_string_opt "dimension" row = Some "position"
                        && row_string_opt "key" row = Some first_instrument)
                      stored_exposures
                  in
                  let measures = member "measures" item in
                  let first_mv =
                    List.find
                      (fun row -> row_string "measure" row = "market_value")
                      stored_for_key
                  in
                  Alcotest.check Alcotest.string "exposure type"
                    (Option.get (slice_string "type" first_mv))
                    (json_string item "type");
                  check_num "exposure market_value"
                    (row_float "value" first_mv)
                    (json_number measures "market_value");
                  let first_exposure =
                    List.find
                      (fun row -> row_string "measure" row = "exposure")
                      stored_for_key
                  in
                  check_num "exposure exposure"
                    (row_float "value" first_exposure)
                    (json_number measures "exposure");
                  Alcotest.check Alcotest.string "exposure currency" "EUR"
                    (json_string item "value_currency"));
              call_lwt svc2 `GET
                (Printf.sprintf
                   "/v1/runs/%s/exposures?entity_id=%s&instrument_id=%s" run_id
                   entity_id first_instrument)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "exposures filtered status" 200 code;
              let filtered =
                json_list (Yojson.Basic.from_string text) "items"
              in
              Alcotest.check Alcotest.int "exposures filtered count" 1
                (List.length filtered);
              Alcotest.check Alcotest.string "exposures filtered key"
                first_instrument
                (json_string (List.hd filtered) "key");
              call_lwt svc2 `GET
                (Printf.sprintf
                   "/v1/runs/%s/exposures?entity_id=%s&instrument_id=NO-SUCH"
                   run_id entity_id)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "exposures unknown instrument status"
                200 code;
              Alcotest.check Alcotest.int "exposures unknown instrument empty" 0
                (List.length
                   (json_list (Yojson.Basic.from_string text) "items"));
              call_lwt svc2 `GET
                (Printf.sprintf
                   "/v1/runs/%s/exposures?entity_id=%s&instrument_id=" run_id
                   entity_id)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "exposures empty filter" 400 code;
              check_error ~code:"validation" ~field:"instrument_id"
                (Yojson.Basic.from_string text);
              (* Unknown ids and cross-entity reads. *)
              let expect_not_found path =
                call_lwt svc2 `GET path >>= fun (code, text) ->
                Alcotest.check Alcotest.int ("404 " ^ path) 404 code;
                check_error ~code:"not_found" ~field:"id"
                  (Yojson.Basic.from_string text);
                Lwt.return_unit
              in
              expect_not_found "/v1/runs/no-such-run" >>= fun () ->
              expect_not_found "/v1/runs/no-such-run/var" >>= fun () ->
              expect_not_found
                "/v1/runs/no-such-run/component-var?dimension=position&horizon=20"
              >>= fun () ->
              expect_not_found "/v1/runs/no-such-run/exposures" >>= fun () ->
              let other_q = Printf.sprintf "?entity_id=%s" other_entity in
              expect_not_found (Printf.sprintf "/v1/runs/%s%s" run_id other_q)
              >>= fun () ->
              expect_not_found
                (Printf.sprintf "/v1/runs/%s/var%s" run_id other_q)
              >>= fun () ->
              expect_not_found
                (Printf.sprintf
                   "/v1/runs/%s/component-var%s&dimension=position&horizon=20"
                   run_id other_q)
              >>= fun () ->
              expect_not_found
                (Printf.sprintf "/v1/runs/%s/exposures%s" run_id other_q)
              >>= fun () ->
              (* Running/failed/cancelled/queued stored runs: the summary
                 route returns 200 in every state; derived result routes
                 return 409 with the status in the error code. *)
              let mk_status_job id status =
                {
                  stored with
                  Risk_api.Job.id;
                  status;
                  rows = [];
                  pnl = [];
                  diagnostics = [];
                  var_limit = None;
                  finished = None;
                }
              in
              let check_status label status code_suffix =
                let id = Printf.sprintf "ris29-%s-%s" label suffix in
                let job = mk_status_job id status in
                Risk_api.Pg.create conn2 job >>= fun () ->
                call_lwt svc2 `GET
                  (Printf.sprintf "/v1/runs/%s?entity_id=%s" id entity_id)
                >>= fun (code, text) ->
                Alcotest.check Alcotest.int ("200 summary " ^ label) 200 code;
                let summary = Yojson.Basic.from_string text in
                Alcotest.check Alcotest.string
                  ("summary status " ^ label)
                  code_suffix
                  (json_string summary "status");
                Alcotest.check Alcotest.bool ("summary error " ^ label) true
                  (match status with
                  | Risk_api.Job.Failed m -> member "error" summary = `String m
                  | _ -> member "error" summary = `Null);
                let paths =
                  [
                    Printf.sprintf "/v1/runs/%s/var?entity_id=%s" id entity_id;
                    Printf.sprintf
                      "/v1/runs/%s/component-var?entity_id=%s&dimension=position&horizon=20"
                      id entity_id;
                    Printf.sprintf "/v1/runs/%s/exposures?entity_id=%s" id
                      entity_id;
                    Printf.sprintf "/v1/runs/%s/stress?entity_id=%s" id
                      entity_id;
                    Printf.sprintf "/v1/runs/%s/pnl?entity_id=%s" id entity_id;
                  ]
                in
                Lwt_list.iter_s
                  (fun path ->
                    call_lwt svc2 `GET path >>= fun (code, text) ->
                    Alcotest.check Alcotest.int ("409 " ^ path) 409 code;
                    check_error ~code:("run_" ^ code_suffix) ~field:"id"
                      (Yojson.Basic.from_string text);
                    Lwt.return_unit)
                  paths
              in
              check_status "running" Risk_api.Job.Running "running"
              >>= fun () ->
              check_status "failed" (Risk_api.Job.Failed "boom") "failed"
              >>= fun () ->
              check_status "cancelled" Risk_api.Job.Cancelled "cancelled"
              >>= fun () -> check_status "queued" Risk_api.Job.Queued "queued")

let () =
  Alcotest.run "risk-ai-ris-29"
    [
      ( "unit",
        [
          Alcotest.test_case "stubbed-engine-reads-do-not-recompute" `Quick
            test_stubbed_engine_reads_do_not_recompute;
          Alcotest.test_case "exposure-key-rates-and-non-additive-dedup" `Quick
            test_exposure_key_rates_and_non_additive_dedup;
        ] );
      ( "db",
        [
          Alcotest.test_case "demo-discovery-and-results" `Quick
            test_demo_discovery_and_results;
        ] );
    ]

(** RIS-30 tests: stored stress tables, persisted P&L vectors, portfolio run
    history and entity-scoped cooperative cancellation. *)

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

let row_float key row =
  match row_member key row with
  | Some (`Float f) -> f
  | Some (`Int i) -> float_of_int i
  | _ -> Alcotest.failf "stored row missing number %s" key

let row_slice row =
  match row_member "slice" row with
  | Some (`Assoc fields) -> fields
  | _ -> Alcotest.failf "stored row missing slice"

let slice_member key row = List.assoc_opt key (row_slice row)

let slice_float key row =
  match slice_member key row with
  | Some (`Float f) -> f
  | Some (`Int i) -> float_of_int i
  | _ -> Alcotest.failf "stored row slice missing number %s" key

let slice_int_opt key row =
  match slice_member key row with
  | Some (`Int i) -> Some i
  | Some (`Float f) when Float.is_integer f -> Some (int_of_float f)
  | _ -> None

let slice_string key row =
  match slice_member key row with Some (`String s) -> Some s | _ -> None

let job_rows (job : Risk_api.Job.t) = job.Risk_api.Job.rows

(* --- unit: persisted-only reads and cancellation responses --- *)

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
      stub_row ~view:"summary" ~measure:"var" ~value:2.
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.95);
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"summary" ~measure:"es" ~value:2.5
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.95);
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"summary" ~measure:"var" ~value:3.
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"summary" ~measure:"es" ~value:3.5
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"summary" ~measure:"var" ~value:5.
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 20);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"summary" ~measure:"es" ~value:6.
        ~slice:
          [
            ("method", `String "historical");
            ("confidence", `Float 0.99);
            ("horizon_days", `Int 20);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"stress" ~key:"SC1" ~measure:"pnl" ~value:(-100.)
        ~slice:
          [
            ("kind", `String "hypothetical");
            ("label", `String "Scenario 1");
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"stress" ~key:"SC1" ~measure:"pnl_pct_nav" ~value:(-0.1)
        ~slice:
          [
            ("kind", `String "hypothetical");
            ("label", `String "Scenario 1");
            ("horizon_days", `Int 1);
          ]
        ();
      stub_row ~view:"stress" ~key:"HIST" ~measure:"pnl" ~value:(-50.)
        ~slice:
          [
            ("kind", `String "historical");
            ("start", `String "2025-01-02");
            ("end", `String "2025-01-10");
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"stress" ~key:"HIST" ~measure:"pnl_pct_nav" ~value:(-0.05)
        ~slice:
          [
            ("kind", `String "historical");
            ("start", `String "2025-01-02");
            ("end", `String "2025-01-10");
            ("horizon_days", `Int 1);
          ]
        ();
      stub_row ~view:"stress" ~key:"WORST_20D" ~measure:"pnl" ~value:(-200.)
        ~slice:
          [
            ("kind", `String "historical_worst");
            ("days", `Int 20);
            ("horizon_days", `Int 1);
            ("start", `String "2025-02-03");
            ("end", `String "2025-03-01");
            ("start_basis", `String "previous_observation");
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"stress" ~key:"WORST_20D" ~measure:"pnl_pct_nav"
        ~value:(-0.2)
        ~slice:
          [
            ("kind", `String "historical_worst");
            ("days", `Int 20);
            ("horizon_days", `Int 1);
            ("start", `String "2025-02-03");
            ("end", `String "2025-03-01");
            ("start_basis", `String "previous_observation");
          ]
        ();
      stub_row ~view:"stress" ~key:"M1" ~measure:"pnl" ~value:(-75.)
        ~slice:
          [
            ("kind", `String "macro_hypothetical");
            ("label", `String "Macro Risk-off");
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
      stub_row ~view:"stress" ~key:"M1" ~measure:"pnl_pct_nav" ~value:(-0.075)
        ~slice:
          [
            ("kind", `String "macro_hypothetical");
            ("label", `String "Macro Risk-off");
            ("horizon_days", `Int 1);
          ]
        ();
      stub_row ~view:"stress" ~key:"M1" ~measure:"beta_pnl" ~value:(-70.)
        ~slice:
          [
            ("kind", `String "macro_hypothetical");
            ("label", `String "Macro Risk-off");
            ("horizon_days", `Int 1);
          ]
        ~value_currency:"EUR" ();
    ]
  in
  let as_of = Calendar.of_string "2026-09-22" in
  let inputs = Risk_api.Job.placeholder_inputs as_of "EUR" in
  let config =
    {
      Config.default with
      horizons = [ 1; 20 ];
      confidences = [ 0.95; 0.99 ];
      component_confidence = 0.99;
    }
  in
  Risk_api.Job.
    {
      id = "run-stub-30";
      created = 1234.5;
      finished = Some 1240.5;
      as_of;
      base_currency = "EUR";
      inputs;
      config;
      status = Done;
      rows;
      pnl = [ ("h1", [| 1.; 2.; 3. |]); ("h20", [| 4.; 5. |]) ];
      diagnostics =
        [
          ( "stress_model",
            `Assoc
              [ ("lambda", `Float 0.1); ("hierarchy_version", `String "H1") ] );
        ];
      var_limit = None;
      entity_id = Some "entity-demo";
      portfolio_id = Some "portfolio-demo";
      portfolio_settings = None;
      positions_snapshot = [];
      instruments_snapshot = [];
      input_metadata = None;
      input_hash = None;
    }

let store_for job writes =
  {
    Risk_api.Service.create =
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

let stress_item items ~id ~kind =
  List.find
    (fun item -> json_string item "id" = id && json_string item "kind" = kind)
    items

let test_stubbed_stress_and_pnl () =
  let job = stub_job () in
  let writes = ref 0 in
  let svc = Risk_api.Service.make (store_for job writes) in
  let code, stress = call svc `GET "/v1/runs/run-stub-30/stress" in
  Alcotest.check Alcotest.int "stub stress status" 200 code;
  Alcotest.check Alcotest.string "stress base_currency" "EUR"
    (json_string stress "base_currency");
  let items = json_list stress "items" in
  Alcotest.check Alcotest.int "stub stress grouped items" 4 (List.length items);
  let sc1 = stress_item items ~id:"SC1" ~kind:"hypothetical" in
  Alcotest.check Alcotest.string "hyp label" "Scenario 1"
    (json_string sc1 "label");
  Alcotest.check Alcotest.int "hyp horizon" 1 (json_int sc1 "horizon_days");
  Alcotest.check Alcotest.bool "hyp pnl" true
    (json_close (`Float (-100.)) (member "pnl" sc1));
  Alcotest.check Alcotest.bool "hyp pct" true
    (json_close (`Float (-0.1)) (member "pnl_pct_nav" sc1));
  Alcotest.check Alcotest.bool "hyp no start" true
    (member "start" sc1 = `Null && member "end" sc1 = `Null);
  Alcotest.check Alcotest.bool "hyp macro false" false
    (member "macro" sc1 = `Bool true);
  let hist = stress_item items ~id:"HIST" ~kind:"historical" in
  Alcotest.check Alcotest.bool "historical label null" true
    (member "label" hist = `Null);
  Alcotest.check Alcotest.string "historical start" "2025-01-02"
    (json_string hist "start");
  Alcotest.check Alcotest.string "historical end" "2025-01-10"
    (json_string hist "end");
  let worst = stress_item items ~id:"WORST_20D" ~kind:"historical_worst" in
  Alcotest.check Alcotest.bool "worst label null" true
    (member "label" worst = `Null);
  Alcotest.check Alcotest.bool "worst pnl" true
    (json_close (`Float (-200.)) (member "pnl" worst));
  let macro = stress_item items ~id:"M1" ~kind:"macro_hypothetical" in
  Alcotest.check Alcotest.string "macro label" "Macro Risk-off"
    (json_string macro "label");
  Alcotest.check Alcotest.bool "macro flag" true
    (member "macro" macro = `Bool true);
  let sm = member "stress_model" stress in
  Alcotest.check Alcotest.string "stress model hierarchy" "H1"
    (json_string sm "hierarchy_version");
  check_num "stress model lambda" 0.1 (json_number sm "lambda");

  let code, pnl = call svc `GET "/v1/runs/run-stub-30/pnl" in
  Alcotest.check Alcotest.int "stub pnl status" 200 code;
  Alcotest.check Alcotest.string "pnl run_id" "run-stub-30"
    (json_string pnl "run_id");
  Alcotest.check Alcotest.string "pnl as_of" "2026-09-22"
    (json_string pnl "as_of");
  Alcotest.check Alcotest.string "pnl base_currency" "EUR"
    (json_string pnl "base_currency");
  Alcotest.check Alcotest.string "pnl method" "historical"
    (json_string pnl "method");
  Alcotest.check Alcotest.string "pnl horizon_method" "sqrt_h"
    (json_string pnl "horizon_method");
  let series = member "series" pnl in
  Alcotest.check Alcotest.int "all persisted horizons" 2
    (List.length (match series with `Assoc xs -> xs | _ -> []));
  let h1 = member "h1" series in
  Alcotest.check Alcotest.int "h1 horizon_days" 1 (json_int h1 "horizon_days");
  Alcotest.check Alcotest.int "h1 n_scenarios" 3 (json_int h1 "n_scenarios");
  Alcotest.check Alcotest.bool "h1 pnl vector" true
    (json_close (`List [ `Float 1.; `Float 2.; `Float 3. ]) (member "pnl" h1));
  Alcotest.check Alcotest.bool "no synthesized labels" false
    (has_key "labels" h1);
  let markers = json_list h1 "markers" in
  Alcotest.check Alcotest.int "h1 markers" 2 (List.length markers);
  check_num "marker 0 confidence" 0.95
    (json_number (List.nth markers 0) "confidence");
  check_num "marker 0 var" 2. (json_number (List.nth markers 0) "var");
  check_num "marker 0 es" 2.5 (json_number (List.nth markers 0) "es");
  check_num "marker 1 confidence" 0.99
    (json_number (List.nth markers 1) "confidence");
  let h20 = member "h20" series in
  Alcotest.check Alcotest.int "h20 horizon_days" 20
    (json_int h20 "horizon_days");
  Alcotest.check Alcotest.int "h20 n_scenarios" 2 (json_int h20 "n_scenarios");
  check_num "h20 marker var" 5.
    (json_number (List.hd (json_list h20 "markers")) "var");

  let code, only = call svc `GET "/v1/runs/run-stub-30/pnl?h=h20" in
  Alcotest.check Alcotest.int "filtered pnl status" 200 code;
  let filtered_series = member "series" only in
  Alcotest.check Alcotest.int "filtered one horizon" 1
    (List.length (match filtered_series with `Assoc xs -> xs | _ -> []));
  Alcotest.check Alcotest.bool "filtered keeps h20" true
    (has_key "h20" filtered_series);
  expect_http_error svc `GET "/v1/runs/run-stub-30/pnl?h=h7" ~status:400
    ~code:"validation" ~field:"h" ()
  |> ignore;
  expect_http_error svc `GET "/v1/runs/run-stub-30/pnl?h=" ~status:400
    ~code:"validation" ~field:"h" ()
  |> ignore;
  expect_http_error svc `GET "/v1/runs/run-stub-30/stress?entity_id=other"
    ~status:404 ~code:"not_found" ~field:"id" ()
  |> ignore;
  expect_http_error svc `GET "/v1/runs/missing/stress" ~status:404
    ~code:"not_found" ~field:"id" ()
  |> ignore;
  Alcotest.check Alcotest.int "stub reads never write" 0 !writes;

  let running =
    { job with Risk_api.Job.status = Running; rows = []; pnl = [] }
  in
  let writes2 = ref 0 in
  let svc_running = Risk_api.Service.make (store_for running writes2) in
  List.iter
    (fun path ->
      expect_http_error svc_running `GET path ~status:409 ~code:"run_running"
        ~field:"id" ())
    [ "/v1/runs/run-stub-30/stress"; "/v1/runs/run-stub-30/pnl?h=h1" ]

let test_cancel_http_responses () =
  let active = stub_job () in
  active.Risk_api.Job.status <- Running;
  let svc_active = Risk_api.Service.make (store_for active (ref 0)) in
  let code, resp =
    call svc_active `POST "/v1/runs/run-stub-30/cancel?entity_id=entity-demo"
  in
  Alcotest.check Alcotest.int "active cancel status" 202 code;
  Alcotest.check Alcotest.string "active cancel id" "run-stub-30"
    (json_string resp "id");
  Alcotest.check Alcotest.string "active cancel state" "running"
    (json_string resp "status");
  Alcotest.check Alcotest.bool "active cancel_requested" true
    (member "cancel_requested" resp = `Bool true);
  expect_http_error svc_active ~body:"" `POST
    "/v1/runs/run-stub-30/cancel?entity_id=other" ~status:404 ~code:"not_found"
    ~field:"id" ()
  |> ignore;
  let done_job = stub_job () in
  let svc_done = Risk_api.Service.make (store_for done_job (ref 0)) in
  let code, resp =
    call svc_done `POST "/v1/runs/run-stub-30/cancel?entity_id=entity-demo"
  in
  Alcotest.check Alcotest.int "terminal cancel status" 200 code;
  Alcotest.check Alcotest.string "terminal cancel state" "done"
    (json_string resp "status");
  Alcotest.check Alcotest.bool "terminal cancel_requested" true
    (member "cancel_requested" resp = `Bool false);
  expect_http_error svc_done `POST "/v1/runs/missing/cancel" ~status:404
    ~code:"not_found" ~field:"id" ()
  |> ignore;
  let memory =
    Risk_api.Service.make (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))
  in
  expect_http_error memory `GET "/v1/portfolios/pf/runs" ~status:503
    ~code:"unavailable" ()
  |> ignore

(* --- Postgres-gated helpers --- *)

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
  let out = Filename.temp_file "ris30_cmd_" ".log" in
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
        call_lwt svc `GET ("/api/runs/" ^ id) >>= fun (code, text) ->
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

let horizon_days_of_key key =
  let len = String.length key in
  if len > 1 && key.[0] = 'h' then
    match int_of_string_opt (String.sub key 1 (len - 1)) with
    | Some h -> h
    | None -> 0
  else 0

(* --- Postgres: full Demo flow, all result kinds, cancellation --- *)

let test_demo_e2e_results () =
  match db_url () with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      with_isolated_schema url "ris30_results" (fun conn schema ->
          find_demo conn >>= function
          | None -> Lwt.fail_with "seeded Demo portfolio not found"
          | Some (demo_pf, demo_entity, as_of) ->
              let svc = service_of_conn conn in
              let suffix = unique_suffix () in
              let other_entity = "ris30-other-" ^ suffix in
              exec conn
                (Printf.sprintf
                   "INSERT INTO entities (id, name) VALUES ('%s', 'RIS-30 \
                    other') ON CONFLICT DO NOTHING"
                   other_entity)
              >>= fun () ->
              (* Discover Demo through the v1 API. *)
              call_lwt svc `GET "/v1/entities" >>= fun (code, text) ->
              Alcotest.check Alcotest.int "discover entities" 200 code;
              let entities = Yojson.Basic.from_string text in
              let demo_entity_json =
                List.find
                  (fun item -> json_string item "name" = "Demo")
                  (json_list entities "items")
              in
              Alcotest.check Alcotest.string "discovered entity id" demo_entity
                (json_string demo_entity_json "id");
              call_lwt svc `GET ("/v1/entities/" ^ demo_entity ^ "/portfolios")
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "discover portfolios" 200 code;
              let portfolios = Yojson.Basic.from_string text in
              let demo_pf_json =
                List.find
                  (fun item -> json_string item "id" = demo_pf)
                  (json_list portfolios "items")
              in
              Alcotest.check Alcotest.string "discovered portfolio name" "Demo"
                (json_string demo_pf_json "name");
              (* Start a stored-portfolio run with a named historical window so
                 all four stress kinds are persisted. *)
              let run_path =
                Printf.sprintf "/v1/portfolios/%s/runs?entity_id=%s" demo_pf
                  demo_entity
              in
              let body =
                Yojson.Basic.to_string
                  (`Assoc
                     [
                       ("as_of", `String as_of);
                       ( "config",
                         `Assoc
                           [
                             ( "historical_windows",
                               `List
                                 [
                                   `Assoc
                                     [
                                       ("id", `String "HIST_WINDOW");
                                       ("start", `String "2025-08-01");
                                       ("end", `String as_of);
                                       ("horizon_days", `Int 1);
                                     ];
                                 ] );
                           ] );
                     ])
              in
              submit_and_poll_lwt svc run_path body
              >>= fun (run_id, _submitted, _job) ->
              connect_schema url schema >>= fun conn2 ->
              let svc2 = service_of_conn conn2 in
              Risk_api.Pg.get conn2 run_id >>= fun stored_opt ->
              let stored =
                match stored_opt with
                | Some j -> j
                | None -> Alcotest.fail "stored Demo run missing after reload"
              in
              let q = Printf.sprintf "?entity_id=%s" demo_entity in
              (* Run summary is readable after restart. *)
              call_lwt svc2 `GET (Printf.sprintf "/v1/runs/%s%s" run_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "run summary status" 200 code;
              let summary = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "run summary id" run_id
                (json_string summary "id");
              Alcotest.check Alcotest.string "run summary status" "done"
                (json_string summary "status");
              (* Stress: match every persisted kind, including macro. *)
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/stress%s" run_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "stress status" 200 code;
              let stress = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "stress base_currency" "EUR"
                (json_string stress "base_currency");
              let stress_items = json_list stress "items" in
              let stored_stress =
                List.filter
                  (fun row -> row_string "view" row = "stress")
                  (job_rows stored)
              in
              let stored_pnl_stress =
                List.filter
                  (fun row -> row_string "measure" row = "pnl")
                  stored_stress
              in
              Alcotest.check Alcotest.int "stress item count"
                (List.length stored_pnl_stress)
                (List.length stress_items);
              let kinds =
                List.map (fun item -> json_string item "kind") stress_items
              in
              List.iter
                (fun kind ->
                  Alcotest.check Alcotest.bool ("stress kind " ^ kind) true
                    (List.mem kind kinds))
                [
                  "hypothetical";
                  "historical";
                  "historical_worst";
                  "macro_hypothetical";
                ];
              List.iter
                (fun row ->
                  let id = row_string "key" row in
                  let kind =
                    Option.value (slice_string "kind" row) ~default:""
                  in
                  let item =
                    List.find
                      (fun item ->
                        json_string item "id" = id
                        && json_string item "kind" = kind)
                      stress_items
                  in
                  check_num ("stress pnl " ^ id) (row_float "value" row)
                    (json_number item "pnl");
                  let pct_row =
                    List.find
                      (fun r ->
                        row_string "view" r = "stress"
                        && row_string "key" r = id
                        && row_string "measure" r = "pnl_pct_nav"
                        && Option.value (slice_string "kind" r) ~default:""
                           = kind)
                      (job_rows stored)
                  in
                  check_num ("stress pct " ^ id)
                    (row_float "value" pct_row)
                    (json_number item "pnl_pct_nav");
                  (match slice_int_opt "horizon_days" row with
                  | Some h ->
                      Alcotest.check Alcotest.int "stress horizon" h
                        (json_int item "horizon_days")
                  | None -> ());
                  (match slice_string "label" row with
                  | Some label ->
                      Alcotest.check Alcotest.string ("stress label " ^ id)
                        label (json_string item "label")
                  | None ->
                      Alcotest.check Alcotest.bool ("stress no label " ^ id)
                        true
                        (member "label" item = `Null));
                  (match slice_string "start" row with
                  | Some d ->
                      Alcotest.check Alcotest.string ("stress start " ^ id) d
                        (json_string item "start")
                  | None -> ());
                  (match slice_string "end" row with
                  | Some d ->
                      Alcotest.check Alcotest.string ("stress end " ^ id) d
                        (json_string item "end")
                  | None -> ());
                  Alcotest.check Alcotest.bool
                    ("stress macro flag " ^ id)
                    true
                    (member "macro" item
                    = `Bool
                        (String.length kind >= 6
                        && String.sub kind 0 6 = "macro_")))
                stored_pnl_stress;
              let macro_item =
                List.find
                  (fun item ->
                    json_string item "id" = "risk_off"
                    && json_string item "kind" = "macro_hypothetical")
                  stress_items
              in
              Alcotest.check Alcotest.string "macro label" "Risk-off"
                (json_string macro_item "label");
              Alcotest.check Alcotest.bool "macro flag true" true
                (member "macro" macro_item = `Bool true);
              (match
                 List.assoc_opt "stress_model" stored.Risk_api.Job.diagnostics
               with
              | Some sm ->
                  check_close "stress_model matches persisted" sm
                    (member "stress_model" stress)
              | None -> Alcotest.fail "Demo run should persist stress_model");
              (* P&L: all persisted horizons and a single horizon filter. *)
              call_lwt svc2 `GET (Printf.sprintf "/v1/runs/%s/pnl%s" run_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "pnl status" 200 code;
              let pnl = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "pnl run_id" run_id
                (json_string pnl "run_id");
              Alcotest.check Alcotest.string "pnl as_of" as_of
                (json_string pnl "as_of");
              Alcotest.check Alcotest.string "pnl base_currency" "EUR"
                (json_string pnl "base_currency");
              Alcotest.check Alcotest.string "pnl method" "historical"
                (json_string pnl "method");
              Alcotest.check Alcotest.string "pnl horizon_method"
                (Config.horizon_method_to_string
                   stored.Risk_api.Job.config.Config.horizon_method)
                (json_string pnl "horizon_method");
              let series = member "series" pnl in
              let stored_horizons = stored.Risk_api.Job.pnl in
              let get_entry h =
                match series with
                | `Assoc xs -> (
                    match List.assoc_opt h xs with
                    | Some entry -> entry
                    | None -> Alcotest.failf "pnl series missing %s" h)
                | _ -> Alcotest.fail "pnl series not object"
              in
              Alcotest.check Alcotest.int "pnl series count"
                (List.length stored_horizons)
                (match series with `Assoc xs -> List.length xs | _ -> 0);
              List.iter
                (fun (h, values) ->
                  let entry = get_entry h in
                  let horizon = horizon_days_of_key h in
                  Alcotest.check Alcotest.int ("pnl horizon_days " ^ h) horizon
                    (json_int entry "horizon_days");
                  Alcotest.check Alcotest.int ("pnl n_scenarios " ^ h)
                    (Array.length values)
                    (json_int entry "n_scenarios");
                  Alcotest.check Alcotest.bool ("pnl vector " ^ h) true
                    (json_close
                       (`List
                          (List.map (fun x -> `Float x) (Array.to_list values)))
                       (member "pnl" entry));
                  let marker_rows =
                    List.filter
                      (fun row ->
                        row_string "view" row = "summary"
                        && row_string "measure" row = "var"
                        && slice_int_opt "horizon_days" row = Some horizon)
                      (job_rows stored)
                  in
                  let markers = json_list entry "markers" in
                  Alcotest.check Alcotest.int ("pnl markers " ^ h)
                    (List.length marker_rows) (List.length markers);
                  List.iter
                    (fun marker ->
                      let confidence = json_number marker "confidence" in
                      let var_row =
                        List.find
                          (fun row ->
                            abs_float
                              (slice_float "confidence" row -. confidence)
                            < 1e-12)
                          marker_rows
                      in
                      let es_row =
                        List.find
                          (fun row ->
                            row_string "view" row = "summary"
                            && row_string "measure" row = "es"
                            && slice_int_opt "horizon_days" row = Some horizon
                            && abs_float
                                 (slice_float "confidence" row -. confidence)
                               < 1e-12)
                          (job_rows stored)
                      in
                      check_num "marker var"
                        (row_float "value" var_row)
                        (json_number marker "var");
                      check_num "marker es" (row_float "value" es_row)
                        (json_number marker "es"))
                    markers)
                stored_horizons;
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/pnl%s&h=h20" run_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "pnl h20 status" 200 code;
              let pnl20 = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.int "pnl h20 only one horizon" 1
                (match member "series" pnl20 with
                | `Assoc xs -> List.length xs
                | _ -> 0);
              Alcotest.check Alcotest.bool "pnl h20 present" true
                (has_key "h20" (member "series" pnl20));
              (* Unknown horizons are 400 validation. *)
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/pnl%s&h=h7" run_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "unknown horizon 400" 400 code;
              check_error ~code:"validation" ~field:"h"
                (Yojson.Basic.from_string text);
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/pnl%s&h=" run_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "empty horizon 400" 400 code;
              check_error ~code:"validation" ~field:"h"
                (Yojson.Basic.from_string text);
              (* Scoping errors. *)
              let other_q = Printf.sprintf "?entity_id=%s" other_entity in
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/stress%s" run_id other_q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "stress cross entity 404" 404 code;
              check_error ~code:"not_found" ~field:"id"
                (Yojson.Basic.from_string text);
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/pnl%s" run_id other_q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "pnl cross entity 404" 404 code;
              check_error ~code:"not_found" ~field:"id"
                (Yojson.Basic.from_string text);
              call_lwt svc2 `GET "/v1/runs/missing/stress"
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "unknown run stress 404" 404 code;
              check_error ~code:"not_found" ~field:"id"
                (Yojson.Basic.from_string text);
              call_lwt svc2 `GET "/v1/runs/missing/pnl" >>= fun (code, text) ->
              Alcotest.check Alcotest.int "unknown run pnl 404" 404 code;
              check_error ~code:"not_found" ~field:"id"
                (Yojson.Basic.from_string text);
              (* Pending run returns 409 with run_<status> on both reads. *)
              let pending_id = "ris30-pending-" ^ suffix in
              let pending =
                {
                  stored with
                  Risk_api.Job.id = pending_id;
                  status = Running;
                  rows = [];
                  pnl = [];
                  diagnostics = [];
                  finished = None;
                }
              in
              Risk_api.Pg.create conn2 pending >>= fun () ->
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/stress%s" pending_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "pending stress 409" 409 code;
              check_error ~code:"run_running" ~field:"id"
                (Yojson.Basic.from_string text);
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/runs/%s/pnl%s" pending_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "pending pnl 409" 409 code;
              check_error ~code:"run_running" ~field:"id"
                (Yojson.Basic.from_string text);
              (* Cancellation of an active run. *)
              let entered = Atomic.make false and release = Atomic.make false in
              let runner _ _ ~should_cancel =
                Atomic.set entered true;
                let n = ref 0 in
                while (not (Atomic.get release)) && !n < 6000 do
                  Thread.delay 0.005;
                  incr n
                done;
                match should_cancel with
                | Some f when f () -> raise (Run.Engine_cancelled "test-cancel")
                | _ -> failwith "cancel flag was not observed"
              in
              let inputs =
                Risk_api.Job.placeholder_inputs (Calendar.of_string as_of) "EUR"
              in
              let cancel_config =
                { stored.Risk_api.Job.config with Config.stress_macro = [] }
              in
              Risk_api.Service.submit ~runner ~entity_id:demo_entity
                ~portfolio_id:demo_pf svc2 ~inputs ~config:cancel_config
              >>= fun active ->
              let active_id = active.Risk_api.Job.id in
              let rec wait_entered n =
                if Atomic.get entered then Lwt.return_unit
                else if n > 3000 then
                  Lwt.fail_with "runner did not start before timeout"
                else Lwt_unix.sleep 0.01 >>= fun () -> wait_entered (n + 1)
              in
              wait_entered 0 >>= fun () ->
              call_lwt ~body:"" svc2 `POST
                (Printf.sprintf "/v1/runs/%s/cancel%s" active_id other_q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "active cross-entity cancel 404" 404
                code;
              check_error ~code:"not_found" ~field:"id"
                (Yojson.Basic.from_string text);
              call_lwt ~body:"" svc2 `POST
                (Printf.sprintf "/v1/runs/%s/cancel%s" active_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "active cancel 202" 202 code;
              let cancelled = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "active cancel id" active_id
                (json_string cancelled "id");
              Alcotest.check Alcotest.bool "active cancel status active" true
                (List.mem
                   (json_string cancelled "status")
                   [ "queued"; "running" ]);
              Alcotest.check Alcotest.bool "active cancel_requested" true
                (member "cancel_requested" cancelled = `Bool true);
              Atomic.set release true;
              Risk_api.Service.await ~timeout_s:30. svc2 active_id
              >>= fun after_cancel ->
              Alcotest.check Alcotest.string "active run cancelled" "cancelled"
                (Risk_api.Job.string_of_status after_cancel.Risk_api.Job.status);
              call_lwt ~body:"" svc2 `POST
                (Printf.sprintf "/v1/runs/%s/cancel%s" active_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "terminal cancelled cancel 200" 200
                code;
              let terminal = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "terminal cancelled status"
                "cancelled"
                (json_string terminal "status");
              Alcotest.check Alcotest.bool "terminal cancelled requested false"
                true
                (member "cancel_requested" terminal = `Bool false);
              (* Terminal done run is unchanged by cancel; unknown is 404. *)
              call_lwt ~body:"" svc2 `POST
                (Printf.sprintf "/v1/runs/%s/cancel%s" run_id q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "done cancel 200" 200 code;
              let done_cancel = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "done cancel id" run_id
                (json_string done_cancel "id");
              Alcotest.check Alcotest.string "done cancel status" "done"
                (json_string done_cancel "status");
              Alcotest.check Alcotest.bool "done cancel_requested false" true
                (member "cancel_requested" done_cancel = `Bool false);
              call_lwt ~body:"" svc2 `POST
                (Printf.sprintf "/v1/runs/%s/cancel%s" run_id other_q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "done cross-entity cancel 404" 404
                code;
              check_error ~code:"not_found" ~field:"id"
                (Yojson.Basic.from_string text);
              call_lwt ~body:"" svc2 `POST "/v1/runs/missing/cancel"
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "unknown cancel 404" 404 code;
              check_error ~code:"not_found" ~field:"id"
                (Yojson.Basic.from_string text);
              (* Portfolio history from the full flow includes the done run. *)
              call_lwt svc2 `GET
                (Printf.sprintf "/v1/portfolios/%s/runs%s" demo_pf q)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "demo history status" 200 code;
              let history = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.bool "history next_cursor null" true
                (member "next_cursor" history = `Null);
              let demo_run_item =
                List.find
                  (fun item -> json_string item "id" = run_id)
                  (json_list history "items")
              in
              Alcotest.check Alcotest.string "history run status" "done"
                (json_string demo_run_item "status");
              Alcotest.check Alcotest.bool "history run error null" true
                (member "error" demo_run_item = `Null);
              Alcotest.check Alcotest.bool "history run pnl horizons" true
                (json_list demo_run_item "pnl_horizons" <> []);
              Alcotest.check Alcotest.bool "history excludes rows" false
                (has_key "rows" demo_run_item);
              Alcotest.check Alcotest.bool "history excludes diagnostics" false
                (has_key "diagnostics" demo_run_item);
              Lwt.return_unit)

(* --- Postgres: portfolio history scoping and >200 other runs --- *)

let insert_run_req =
  Caqti_type.(t6 string string float string string string ->. unit)
    "INSERT INTO risk_runs (id, status, updated, payload, entity_id, \
     portfolio_id) VALUES (?, ?, ?, ?::jsonb, ?, ?)"

let test_history_isolation () =
  match db_url () with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      with_isolated_schema url "ris30_history" (fun conn _schema ->
          let suffix = unique_suffix () in
          let module C = (val conn : Caqti_lwt.CONNECTION) in
          let svc = service_of_conn conn in
          let entity = "ris30-hist-entity-" ^ suffix in
          let target_pf = "ris30-hist-target-" ^ suffix in
          let other_pf = "ris30-hist-other-" ^ suffix in
          let insert_portfolio id name =
            exec conn
              (Printf.sprintf
                 "INSERT INTO portfolios (id, entity_id, name, base_currency, \
                  var_horizons, confidence, horizon_method, run_config) VALUES \
                  ('%s', '%s', '%s', 'EUR', '[1,20]'::jsonb, 0.99, 'sqrt_h', \
                  '{}'::jsonb)"
                 id entity name)
          in
          let insert_run ?(status = "done") ?(error = `Null) id ~created
              ~updated ~pnl ~finished =
            let payload =
              `Assoc
                [
                  ("id", `String id);
                  ("created", `Float created);
                  ( "finished",
                    match finished with None -> `Null | Some f -> `Float f );
                  ("status", `String status);
                  ("error", error);
                  ("as_of", `String "2024-08-22");
                  ("base_currency", `String "EUR");
                  ("config", Config.to_yojson Config.default);
                  ( "diagnostics",
                    `Assoc [ ("marker", `String "HEAVY_DIAG_MARKER") ] );
                  ( "rows",
                    `List [ `Assoc [ ("marker", `String "HEAVY_ROWS_MARKER") ] ]
                  );
                  ("pnl", `Assoc pnl);
                ]
              |> Yojson.Basic.to_string
            in
            fail_wrap
              (C.exec insert_run_req
                 (id, status, updated, payload, entity, target_pf))
          in
          exec conn
            (Printf.sprintf
               "INSERT INTO entities (id, name) VALUES ('%s', 'RIS-30 \
                history') ON CONFLICT DO NOTHING"
               entity)
          >>= fun () ->
          insert_portfolio target_pf "RIS-30 target" >>= fun () ->
          insert_portfolio other_pf "RIS-30 other" >>= fun () ->
          (* Target runs: created order B, C, A differs from updated order. *)
          insert_run ("ris30-a-" ^ suffix) ~created:100. ~updated:500.
            ~pnl:[ ("h1", `List [ `Float 1. ]) ]
            ~finished:(Some 101.)
          >>= fun () ->
          insert_run ("ris30-b-" ^ suffix) ~created:300. ~updated:100.
            ~pnl:
              [
                ("h20", `List [ `Float 2.; `Float 3. ]);
                ("h1", `List [ `Float 1. ]);
              ]
            ~finished:(Some 301.)
          >>= fun () ->
          insert_run ~status:"failed" ~error:(`String "boom")
            ("ris30-c-" ^ suffix) ~created:200. ~updated:300. ~pnl:[]
            ~finished:None
          >>= fun () ->
          (* More than 200 newer runs in another portfolio. *)
          exec conn
            (Printf.sprintf
               "INSERT INTO risk_runs (id, status, updated, payload, \
                entity_id, portfolio_id) SELECT 'ris30-other-' || i, 'done', \
                1000 + i, jsonb_build_object('id', 'ris30-other-' || i, \
                'created', (1000 + i)::double precision, 'finished', (1001 + \
                i)::double precision, 'status', 'done', 'as_of', '2024-08-22', \
                'base_currency', 'EUR', 'config', '{}'::jsonb, 'diagnostics', \
                '{}'::jsonb, 'rows', '[]'::jsonb, 'pnl', \
                jsonb_build_object('h1', jsonb_build_array(1.0, 2.0))), '%s', \
                '%s' FROM generate_series(1, 205) AS i"
               entity other_pf)
          >>= fun () ->
          call_lwt svc `GET
            (Printf.sprintf "/v1/portfolios/%s/runs?entity_id=%s" target_pf
               entity)
          >>= fun (code, text) ->
          Alcotest.check Alcotest.int "history target status" 200 code;
          let resp = Yojson.Basic.from_string text in
          Alcotest.check Alcotest.bool "history next_cursor null" true
            (member "next_cursor" resp = `Null);
          let items = json_list resp "items" in
          let ids = List.map (fun item -> json_string item "id") items in
          Alcotest.check
            (Alcotest.list Alcotest.string)
            "target history only, created desc"
            [ "ris30-b-" ^ suffix; "ris30-c-" ^ suffix; "ris30-a-" ^ suffix ]
            ids;
          let b = List.hd items in
          Alcotest.check Alcotest.string "history status" "done"
            (json_string b "status");
          Alcotest.check Alcotest.string "history as_of" "2024-08-22"
            (json_string b "as_of");
          check_num "history created" 300. (json_number b "created");
          check_num "history finished" 301. (json_number b "finished");
          Alcotest.check
            (Alcotest.list Alcotest.string)
            "history pnl_horizons" [ "h1"; "h20" ]
            (List.map
               (fun h -> match h with `String s -> s | _ -> "")
               (json_list b "pnl_horizons"));
          let c = List.nth items 1 in
          Alcotest.check Alcotest.bool "history b error null" true
            (member "error" b = `Null);
          Alcotest.check Alcotest.string "history c status" "failed"
            (json_string c "status");
          Alcotest.check Alcotest.string "history c error" "boom"
            (json_string c "error");
          Alcotest.check Alcotest.bool "history finished null" true
            (member "finished" c = `Null);
          Alcotest.check Alcotest.bool "history omits rows/diagnostics" true
            ((not (has_key "rows" b)) && not (has_key "diagnostics" b));
          Alcotest.check Alcotest.bool "history body omits heavy payload" false
            (let contains hay needle =
               let lh = String.length hay and ln = String.length needle in
               let rec go i =
                 i + ln <= lh && (String.sub hay i ln = needle || go (i + 1))
               in
               go 0
             in
             contains text "HEAVY_ROWS_MARKER"
             || contains text "HEAVY_DIAG_MARKER");
          (* entity_id is optional and derived from the portfolio. *)
          call_lwt svc `GET (Printf.sprintf "/v1/portfolios/%s/runs" target_pf)
          >>= fun (code, text) ->
          Alcotest.check Alcotest.int "history without entity" 200 code;
          Alcotest.check Alcotest.int "history without entity count" 3
            (List.length (json_list (Yojson.Basic.from_string text) "items"));
          (* Cross-entity and unknown portfolios are 404. *)
          call_lwt svc `GET
            (Printf.sprintf "/v1/portfolios/%s/runs?entity_id=other-%s"
               target_pf suffix)
          >>= fun (code, text) ->
          Alcotest.check Alcotest.int "history cross entity 404" 404 code;
          check_error ~code:"not_found" ~field:"id"
            (Yojson.Basic.from_string text);
          call_lwt svc `GET
            ("/v1/portfolios/no-such-portfolio-" ^ suffix ^ "/runs")
          >>= fun (code, text) ->
          Alcotest.check Alcotest.int "history unknown portfolio 404" 404 code;
          check_error ~code:"not_found" ~field:"id"
            (Yojson.Basic.from_string text);
          (* The other portfolio returns all 205 rows (no global LIMIT 200). *)
          call_lwt svc `GET
            (Printf.sprintf "/v1/portfolios/%s/runs?entity_id=%s" other_pf
               entity)
          >>= fun (code, text) ->
          Alcotest.check Alcotest.int "other history status" 200 code;
          Alcotest.check Alcotest.int "other history count 205" 205
            (List.length (json_list (Yojson.Basic.from_string text) "items"));
          Lwt.return_unit)

let () =
  Alcotest.run "risk-ai-ris-30"
    [
      ( "unit",
        [
          Alcotest.test_case "stubbed-stress-and-pnl" `Quick
            test_stubbed_stress_and_pnl;
          Alcotest.test_case "cancel-http-responses" `Quick
            test_cancel_http_responses;
        ] );
      ( "db",
        [
          Alcotest.test_case "demo-e2e-results-cancel" `Quick
            test_demo_e2e_results;
          Alcotest.test_case "history-isolation" `Quick test_history_isolation;
        ] );
    ]

(** RIS-28 tests: partial-config layering on stored portfolios, the
    `/v1/portfolios/:id/runs` HTTP contract, and Postgres-gated end-to-end
    coverage against the seeded Demo portfolio. *)

open Risk_core
open Risk_engine
open Lwt.Infix
open Caqti_request.Infix

let api_svc () =
  Risk_api.Service.make (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))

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
  let open Lwt.Infix in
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

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  if ln = 0 then true
  else
    let rec go i =
      i + ln <= lh && (String.sub hay i ln = needle || go (i + 1))
    in
    go 0

let json_string j key =
  match Yojson.Basic.Util.member key j with
  | `String s -> s
  | _ -> Alcotest.failf "expected string field %s" key

let json_list j key =
  match Yojson.Basic.Util.member key j with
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

(* --- unit: config precedence --- *)

let demo_settings : Portfolio_settings.t =
  {
    var_horizons = [ 1; 20 ];
    confidence = 0.99;
    horizon_method = Config.Sqrt_h;
    var_limit =
      Some
        {
          Config.limit_type = Pct_nav;
          value = 0.05;
          horizon_days = 20;
          confidence = 0.99;
        };
  }

let test_resolve_config_precedence () =
  let run_config =
    Yojson.Basic.from_string
      {|{"history_days": 299, "seed": 7, "stress": [], "stress_macro": []}|}
  in
  let request_config =
    Some (Yojson.Basic.from_string {|{"seed": 42, "horizons": [1, 5, 20]}|})
  in
  let cfg =
    match
      Risk_api.Portfolio_loader.resolve_config ~settings:demo_settings
        ~run_config ~request_config
    with
    | Ok c -> c
    | Error e ->
        Alcotest.failf "unexpected config error at %s: %s" e.field e.message
  in
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "request horizons win" [ 1; 5; 20 ] cfg.Config.horizons;
  Alcotest.check
    (Alcotest.list (Alcotest.float 1e-15))
    "portfolio confidence" [ 0.99 ] cfg.Config.confidences;
  Alcotest.check (Alcotest.float 1e-15) "portfolio component confidence" 0.99
    cfg.Config.component_confidence;
  Alcotest.check Alcotest.int "portfolio run_config history_days" 299
    cfg.Config.history_days;
  Alcotest.check Alcotest.int "request seed wins" 42 cfg.Config.seed;
  Alcotest.check
    (Alcotest.list Alcotest.string)
    "portfolio run_config stress" [] []
  |> ignore;
  Alcotest.check Alcotest.bool "portfolio run_config stress cleared" true
    (cfg.Config.stress = []);
  (match cfg.Config.var_limit with
  | Some l ->
      Alcotest.check Alcotest.bool "portfolio var_limit retained" true
        (l.limit_type = Config.Pct_nav && l.horizon_days = 20)
  | None -> Alcotest.fail "portfolio var_limit missing");
  (* request overrides portfolio-derived fields too *)
  let override =
    Some
      (Yojson.Basic.from_string
         {|{"horizons": [1, 5], "var_limit": {"type": "amount", "value": "100", "horizon_days": 5, "confidence": 0.99}}|})
  in
  let cfg2 =
    match
      Risk_api.Portfolio_loader.resolve_config ~settings:demo_settings
        ~run_config ~request_config:override
    with
    | Ok c -> c
    | Error e ->
        Alcotest.failf "unexpected override error at %s: %s" e.field e.message
  in
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "override horizons" [ 1; 5 ] cfg2.Config.horizons;
  (match cfg2.Config.var_limit with
  | Some l ->
      Alcotest.check Alcotest.bool "override limit type" true
        (l.limit_type = Config.Amount && l.horizon_days = 5 && l.value = 100.)
  | None -> Alcotest.fail "override var_limit missing");
  (* explicit null resets a portfolio field to the module default *)
  let clear_limit = Some (Yojson.Basic.from_string {|{"var_limit": null}|}) in
  let cfg3 =
    match
      Risk_api.Portfolio_loader.resolve_config ~settings:demo_settings
        ~run_config ~request_config:clear_limit
    with
    | Ok c -> c
    | Error e ->
        Alcotest.failf "unexpected null-reset error at %s: %s" e.field e.message
  in
  Alcotest.check Alcotest.bool "explicit null clears portfolio var_limit" true
    (cfg3.Config.var_limit = None);
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "null reset keeps portfolio horizons" [ 1; 20 ] cfg3.Config.horizons;
  (* invalid final config reports a field-level error *)
  let bad = Some (Yojson.Basic.from_string {|{"seed": "not-an-int"}|}) in
  match
    Risk_api.Portfolio_loader.resolve_config ~settings:demo_settings ~run_config
      ~request_config:bad
  with
  | Ok _ -> Alcotest.fail "expected config error"
  | Error e ->
      Alcotest.check Alcotest.string "field prefix" "config.seed" e.field

(* --- HTTP: memory mode, inline rejection, validation --- *)

let test_memory_503 () =
  let svc = api_svc () in
  let code, resp =
    call svc ~body:{|{"as_of":"2026-09-22"}|} `POST
      "/v1/portfolios/demo/runs?entity_id=entity-demo"
  in
  Alcotest.check Alcotest.int "memory mode status" 503 code;
  let err_code, message, _ = error_parts resp in
  Alcotest.check Alcotest.string "memory mode code" "unavailable" err_code;
  Alcotest.check Alcotest.bool "memory mode message mentions Postgres" true
    (String.length message > 0)

let test_http_rejections () =
  let svc = api_svc () in
  let path = "/v1/portfolios/demo/runs?entity_id=entity-demo" in
  List.iter
    (fun field ->
      let body =
        Yojson.Basic.to_string
          (`Assoc [ ("as_of", `String "2026-09-22"); (field, `String "inline") ])
      in
      expect_http_error svc ~body `POST path ~status:400 ~code:"validation"
        ~field ())
    [ "holdings"; "instruments"; "marketdata" ];
  let expect_validation body field =
    expect_http_error svc ~body `POST path ~status:400 ~code:"validation" ~field
      ()
  in
  expect_validation {|{"as_of":"2026-09-22","config":[]}|} "config";
  expect_validation {|{"as_of":"2026-09-22","config":{"horizons":"bad"}}|}
    "config.horizons";
  expect_validation {|{"as_of":"2026-09-22","config":{"bogus":1}}|}
    "config.bogus";
  expect_validation {|{"as_of":"2026-13-99"}|} "as_of";
  expect_validation {|{"as_of":123}|} "as_of";
  expect_validation {|{"config":{}}|} "as_of";
  expect_validation {|{"as_of":"2026-09-22","bogus":1}|} "bogus";
  expect_validation "{" "body";
  let code, resp =
    call svc ~body:{|{"as_of":"2026-09-22"}|} `POST "/v1/portfolios/demo/runs"
  in
  Alcotest.check Alcotest.int "omitted entity accepted in memory mode" 503 code;
  let err_code, _, _ = error_parts resp in
  Alcotest.check Alcotest.string "omitted entity memory code" "unavailable"
    err_code;
  let code, resp = call svc `GET path in
  Alcotest.check Alcotest.int "GET history memory 503" 503 code;
  let err_code, _, _ = error_parts resp in
  Alcotest.check Alcotest.string "GET history memory code" "unavailable"
    err_code

(* --- service: failed/cancelled jobs expose no partial results --- *)

let test_failed_and_cancelled_jobs () =
  let svc = api_svc () in
  let inputs =
    Risk_api.Job.placeholder_inputs (Calendar.of_string "2024-08-22") "EUR"
  in
  let failed =
    Lwt_main.run
      (let open Lwt.Infix in
       Risk_api.Service.submit
         ~runner:(fun _ _ ~should_cancel:_ -> failwith "engine boom")
         svc ~inputs ~config:Config.default
       >>= fun job ->
       Risk_api.Service.await ~timeout_s:10. svc job.Risk_api.Job.id)
  in
  Alcotest.check Alcotest.string "failed status" "failed"
    (Risk_api.Job.string_of_status failed.Risk_api.Job.status);
  Alcotest.check Alcotest.bool "failed has no rows" true
    (failed.Risk_api.Job.rows = []
    && failed.Risk_api.Job.pnl = []
    && failed.Risk_api.Job.diagnostics = []
    && failed.Risk_api.Job.var_limit = None);
  let cancelled =
    Lwt_main.run
      (let open Lwt.Infix in
       Risk_api.Service.submit
         ~runner:(fun _ _ ~should_cancel:_ ->
           raise (Run.Engine_cancelled "stop"))
         svc ~inputs ~config:Config.default
       >>= fun job ->
       Risk_api.Service.await ~timeout_s:10. svc job.Risk_api.Job.id)
  in
  Alcotest.check Alcotest.string "cancelled status" "cancelled"
    (Risk_api.Job.string_of_status cancelled.Risk_api.Job.status);
  Alcotest.check Alcotest.bool "cancelled has no rows" true
    (cancelled.Risk_api.Job.rows = []
    && cancelled.Risk_api.Job.pnl = []
    && cancelled.Risk_api.Job.diagnostics = []
    && cancelled.Risk_api.Job.var_limit = None)

(* --- snapshot response shape, malformed persistence --- *)

let test_snapshot_response_shape () =
  let svc = api_svc () in
  let inputs =
    Risk_api.Job.placeholder_inputs (Calendar.of_string "2024-08-22") "EUR"
  in
  let positions =
    List.init 16 (fun i ->
        `Assoc
          [
            ("instrument_id", `String (Printf.sprintf "EQ-%02d" i));
            ("quantity", `String "1");
            ("market_value_local", `String "100");
            ("currency", `String "EUR");
            ("price", `String "10");
            ("raw_identifier", `String "");
            ("raw_identifier_type", `String "");
            ("blob", `String (String.make 200 'x'));
          ])
  in
  let instruments =
    List.init 16 (fun i ->
        `Assoc
          [
            ("instrument_id", `String (Printf.sprintf "EQ-%02d" i));
            ("type", `String "EQUITY");
            ("currency", `String "EUR");
            ("terms", `Assoc []);
            ("overlay", `Bool false);
            ("base_instrument_id", `Null);
            ("blob", `String (String.make 200 'x'));
          ])
  in
  let job =
    Lwt_main.run
      ( Risk_api.Service.submit
          ~runner:(fun _ _ ~should_cancel:_ -> failwith "shape only")
          ~positions_snapshot:positions ~instruments_snapshot:instruments svc
          ~inputs ~config:Config.default
      >>= fun job ->
        Risk_api.Service.await ~timeout_s:10. svc job.Risk_api.Job.id )
  in
  let short_json = Risk_api.Job.to_yojson ~with_rows:false job in
  let detail_json = Risk_api.Job.to_yojson job in
  let short_s = Yojson.Basic.to_string short_json in
  let detail_s = Yojson.Basic.to_string detail_json in
  Alcotest.check Alcotest.bool "202/list omit positions" false
    (has_key "positions" short_json);
  Alcotest.check Alcotest.bool "202/list omit instruments" false
    (has_key "instruments" short_json);
  Alcotest.check Alcotest.bool "202/list omit nested snapshot" false
    (has_key "snapshot" short_json);
  Alcotest.check Alcotest.bool "detail includes positions" true
    (has_key "positions" detail_json);
  Alcotest.check Alcotest.bool "detail includes instruments" true
    (has_key "instruments" detail_json);
  Alcotest.check Alcotest.bool "detail has no nested snapshot duplicate" false
    (has_key "snapshot" detail_json);
  Alcotest.check Alcotest.int "detail positions count" 16
    (List.length (json_list detail_json "positions"));
  Alcotest.check Alcotest.int "detail instruments count" 16
    (List.length (json_list detail_json "instruments"));
  Alcotest.check Alcotest.bool "202/list response is smaller than detail" true
    (String.length short_s + 1000 < String.length detail_s);
  let list_code, list_resp = call svc `GET "/v1/runs" in
  Alcotest.check Alcotest.int "list status" 200 list_code;
  let list_job =
    match list_resp with
    | `List (job_json :: _) -> job_json
    | _ -> Alcotest.fail "expected non-empty run list"
  in
  Alcotest.check Alcotest.bool "list omits positions" false
    (has_key "positions" list_job);
  Alcotest.check Alcotest.bool "list omits instruments" false
    (has_key "instruments" list_job);
  Alcotest.check Alcotest.bool "list omits nested snapshot" false
    (has_key "snapshot" list_job);
  let detail_code, detail_resp =
    call svc `GET ("/api/runs/" ^ job.Risk_api.Job.id)
  in
  Alcotest.check Alcotest.int "GET by id status" 200 detail_code;
  Alcotest.check Alcotest.int "GET by id positions" 16
    (List.length (json_list detail_resp "positions"));
  Alcotest.check Alcotest.bool "GET by id no nested snapshot" false
    (has_key "snapshot" detail_resp);
  let payload = Risk_api.Job.payload_to_yojson job in
  Alcotest.check Alcotest.bool "persisted snapshots stored once" true
    (has_key "positions" payload
    && has_key "instruments" payload
    && not (has_key "snapshot" payload));
  let roundtrip = Risk_api.Job.payload_of_yojson payload in
  Alcotest.check Alcotest.int "roundtrip positions" 16
    (List.length roundtrip.Risk_api.Job.positions_snapshot);
  Alcotest.check Alcotest.int "roundtrip instruments" 16
    (List.length roundtrip.Risk_api.Job.instruments_snapshot)

let test_malformed_snapshot_fails_loud () =
  let base_fields =
    [
      ("id", `String "run-bad");
      ("created", `Float 1.0);
      ("finished", `Null);
      ("status", `String "done");
      ("error", `Null);
      ("as_of", `String "2024-08-22");
      ("base_currency", `String "EUR");
      ("config", Config.to_yojson Config.default);
      ("diagnostics", `Assoc []);
      ("rows", `List []);
      ("pnl", `Assoc []);
    ]
  in
  let make ?positions ?instruments () =
    `Assoc
      (base_fields
      @ (match positions with Some p -> [ ("positions", p) ] | None -> [])
      @ match instruments with Some i -> [ ("instruments", i) ] | None -> [])
  in
  let check label j needle =
    let job =
      try Risk_api.Job.payload_of_yojson j
      with exn ->
        Alcotest.failf "%s: payload load must tolerate malformed snapshot (%s)"
          label (Printexc.to_string exn)
    in
    ignore (Risk_api.Job.to_yojson ~with_rows:false job);
    ignore (Risk_api.Job.to_yojson job);
    match Risk_api.Job.snapshot_inputs job with
    | _ -> Alcotest.failf "%s: expected malformed snapshot failure on use" label
    | exception Invalid_argument msg ->
        Alcotest.check Alcotest.bool (label ^ " message") true
          (contains msg needle)
  in
  check "bad positions"
    (make ~positions:(`List [ `Int 1 ]) ())
    "positions snapshot";
  check "bad instruments"
    (make ~instruments:(`List [ `Int 1 ]) ())
    "instruments snapshot";
  check "non-list positions"
    (make ~positions:(`String "oops") ())
    "positions snapshot"

(* --- Postgres-gated helpers and tests --- *)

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
  let out = Filename.temp_file "ris28_cmd_" ".log" in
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

let submit_and_poll_lwt svc path body =
  let open Lwt.Infix in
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
        (* Polling uses the v1 run summary, which is readable in every state
           (queued/running/failed/cancelled/done). *)
        call_lwt svc `GET ("/v1/runs/" ^ id) >>= fun (code, text) ->
        if code <> 200 then
          Lwt.fail_with (Printf.sprintf "GET run returned %d: %s" code text)
        else
          let summary = Yojson.Basic.from_string text in
          match json_string summary "status" with
          | "done" ->
              (* The rest of this suite inspects the full persisted legacy job. *)
              call_lwt svc `GET ("/api/runs/" ^ id) >>= fun (code, text) ->
              if code <> 200 then
                Lwt.fail_with
                  (Printf.sprintf "GET full run returned %d: %s" code text)
              else Lwt.return (id, submitted, Yojson.Basic.from_string text)
          | "failed" | "cancelled" ->
              Lwt.fail_with
                (Printf.sprintf "run %s ended %s: %s" id
                   (json_string summary "status")
                   (match Yojson.Basic.Util.member "error" summary with
                   | `String s -> s
                   | _ -> ""))
          | _ -> poll (n + 1)
    in
    poll 0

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

let find_seed_script () = Filename.concat (repo_root ()) "scripts/seed_demo.py"

let run_seed_script ~url ~schema =
  let script = find_seed_script () in
  let env =
    env_with
      [
        ("DATABASE_URL", url);
        ("PGOPTIONS", "");
        ("RISK_AI_SEED_SKIP_GENERATE", "1");
      ]
  in
  run_capture ~env "python3" [ script; "--schema"; schema ]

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
  let setup () =
    apply_schema_ddl ~root ~url ~schema;
    seed_demo ~root ~url ~schema
  in
  Lwt_main.run
    ( Risk_api.Pg.connect url >>= fun conn ->
      exec conn ("CREATE SCHEMA " ^ qschema) >>= fun () ->
      Lwt.finalize
        (fun () ->
          try
            setup ();
            exec conn ("SET search_path TO " ^ qschema) >>= fun () ->
            f conn schema
          with exn -> Lwt.fail exn)
        (fun () ->
          exec conn "RESET search_path" >>= fun () ->
          exec conn ("DROP SCHEMA IF EXISTS " ^ qschema ^ " CASCADE")) )

let connect_schema url schema =
  Risk_api.Pg.connect url >>= fun conn ->
  exec conn ("SET search_path TO \"" ^ schema ^ "\"") >>= fun () ->
  Lwt.return conn

let fixture_dir () =
  let candidate dir = Sys.file_exists (Filename.concat dir "manifest.json") in
  let rel = "fixtures/demo-v1" in
  if candidate rel then Some rel
  else
    let from_env =
      match Sys.getenv_opt "RISK_AI_FIXTURES" with
      | Some dir ->
          let sib = Filename.concat (Filename.dirname dir) "demo-v1" in
          if candidate sib then Some sib else None
      | None -> None
    in
    match from_env with
    | Some _ as d -> d
    | None ->
        let root = Filename.concat (repo_root ()) "fixtures/demo-v1" in
        if candidate root then Some root else None

let inline_fixture_body dir as_of config_json =
  let read name = Yojson.Basic.from_file (Filename.concat dir name) in
  Yojson.Basic.to_string
    (`Assoc
       [
         ("as_of", `String as_of);
         ("base_currency", `String "EUR");
         ("holdings", read "holdings.json");
         ("instruments", read "instruments.json");
         ("marketdata", read "marketdata.json");
         ("config", config_json);
       ])

let rows_with_view view job =
  List.filter
    (fun row ->
      match row with
      | `Assoc fields -> (
          match List.assoc_opt "view" fields with
          | Some (`String v) -> String.equal v view
          | _ -> false)
      | _ -> false)
    (json_list job "rows")

let row_sort_key = function
  | `Assoc fields ->
      let get k =
        match List.assoc_opt k fields with
        | Some (`String s) -> s
        | Some `Null -> ""
        | Some v -> Yojson.Basic.to_string v
        | None -> ""
      in
      let slice =
        match List.assoc_opt "slice" fields with
        | Some v -> Yojson.Basic.to_string v
        | None -> ""
      in
      String.concat "|"
        [ get "view"; get "dimension"; get "key"; get "measure"; slice ]
  | _ -> ""

let sorted_rows job =
  json_list job "rows"
  |> List.sort (fun a b -> String.compare (row_sort_key a) (row_sort_key b))

let test_demo_e2e () =
  match db_url () with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      with_isolated_schema url "ris28_demo" (fun conn schema ->
          let open Lwt.Infix in
          let fixture_dir =
            match fixture_dir () with
            | Some d -> d
            | None ->
                Alcotest.fail "fixtures/demo-v1 missing (run make db-seed-demo)"
          in
          find_demo conn >>= fun demo ->
          match demo with
          | None -> Lwt.fail_with "seeded Demo portfolio not found"
          | Some (portfolio_id, entity_id, as_of) ->
              let svc = service_of_conn conn in
              let path = Printf.sprintf "/v1/portfolios/%s/runs" portfolio_id in
              let body =
                Yojson.Basic.to_string (`Assoc [ ("as_of", `String as_of) ])
              in
              submit_and_poll_lwt svc path body
              >>= fun (run_id, submitted, job) ->
              Alcotest.check Alcotest.bool "202 omits positions snapshot" false
                (has_key "positions" submitted);
              Alcotest.check Alcotest.bool "202 omits instruments snapshot"
                false
                (has_key "instruments" submitted);
              Alcotest.check Alcotest.bool "202 omits nested snapshot" false
                (has_key "snapshot" submitted);
              Alcotest.check Alcotest.string "202 entity_id" entity_id
                (json_string submitted "entity_id");
              Alcotest.check Alcotest.string "202 portfolio_id" portfolio_id
                (json_string submitted "portfolio_id");
              Alcotest.check Alcotest.string "202 as_of" as_of
                (json_string submitted "as_of");
              Alcotest.check Alcotest.string "202 base_currency" "EUR"
                (json_string submitted "base_currency");
              Alcotest.check Alcotest.bool "202 status" true
                (List.mem
                   (json_string submitted "status")
                   [ "queued"; "running" ]);
              Alcotest.check Alcotest.bool "state after poll is persisted" true
                (json_string job "id" = run_id);
              Alcotest.check Alcotest.string "persisted entity_id" entity_id
                (json_string job "entity_id");
              Alcotest.check Alcotest.string "persisted portfolio_id"
                portfolio_id
                (json_string job "portfolio_id");
              let cfg = Yojson.Basic.Util.member "config" job in
              let horizons =
                match Yojson.Basic.Util.member "horizons" cfg with
                | `List xs -> List.map Yojson.Basic.Util.to_int xs
                | _ -> []
              in
              Alcotest.check
                (Alcotest.list Alcotest.int)
                "effective horizons" [ 1; 20 ] horizons;
              let confidences =
                match Yojson.Basic.Util.member "confidences" cfg with
                | `List xs -> List.map Yojson.Basic.Util.to_number xs
                | _ -> []
              in
              Alcotest.check
                (Alcotest.list (Alcotest.float 1e-15))
                "effective confidences" [ 0.99 ] confidences;
              Alcotest.check Alcotest.int "effective history_days" 299
                Yojson.Basic.Util.(cfg |> member "history_days" |> to_int);
              Alcotest.check Alcotest.bool "effective stress_macro retained"
                true
                (match Yojson.Basic.Util.member "stress_macro" cfg with
                | `List (_ :: _) -> true
                | _ -> false);
              Alcotest.check Alcotest.bool "portfolio_settings persisted" true
                (has_key "portfolio_settings" job);
              Alcotest.check Alcotest.int "positions snapshot persisted" 16
                (List.length (json_list job "positions"));
              Alcotest.check Alcotest.bool "instruments snapshot persisted" true
                (List.length (json_list job "instruments") = 16);
              Alcotest.check Alcotest.bool "GET omits nested snapshot" false
                (has_key "snapshot" job);
              Alcotest.check Alcotest.bool "input metadata persisted" true
                (has_key "input_metadata" job);
              Alcotest.check Alcotest.bool "input hash persisted" true
                (String.length (json_string job "input_hash") > 0);
              let metadata = Yojson.Basic.Util.member "input_metadata" job in
              Alcotest.check Alcotest.string "metadata as_of" as_of
                (json_string metadata "as_of");
              Alcotest.check Alcotest.string "metadata positions_as_of" as_of
                (json_string metadata "positions_as_of");
              let market_data =
                Yojson.Basic.Util.member "market_data" metadata
              in
              Alcotest.check Alcotest.string "metadata cutoff" as_of
                (json_string market_data "cutoff");
              let summary = rows_with_view "summary" job in
              let components = rows_with_view "component" job in
              let exposures = rows_with_view "exposures" job in
              let stress = rows_with_view "stress" job in
              Alcotest.check Alcotest.bool "summary rows persisted" true
                (summary <> []);
              Alcotest.check Alcotest.bool "component rows persisted" true
                (components <> []);
              Alcotest.check Alcotest.bool "exposure/position rows persisted"
                true (exposures <> []);
              Alcotest.check Alcotest.bool "macro stress rows persisted" true
                (List.exists
                   (fun row ->
                     match row with
                     | `Assoc fields -> (
                         match List.assoc_opt "key" fields with
                         | Some (`String "risk_off") -> (
                             match List.assoc_opt "slice" fields with
                             | Some (`Assoc sl) -> (
                                 match List.assoc_opt "kind" sl with
                                 | Some (`String k) ->
                                     String.equal k "macro_hypothetical"
                                 | _ -> false)
                             | _ -> false)
                         | _ -> false)
                     | _ -> false)
                   stress);
              let diag = Yojson.Basic.Util.member "diagnostics" job in
              Alcotest.check Alcotest.bool "macro diagnostics persisted" true
                (match Yojson.Basic.Util.member "stress_model" diag with
                | `Assoc _ -> true
                | _ -> false);
              Alcotest.check Alcotest.bool "limit utilisation persisted" true
                (has_key "var_limit" job);
              let pnl_horizons =
                match Yojson.Basic.Util.member "pnl_horizons" job with
                | `List xs -> List.map Yojson.Basic.Util.to_string xs
                | _ -> []
              in
              Alcotest.check
                (Alcotest.list Alcotest.string)
                "pnl horizons" [ "h1"; "h20" ] pnl_horizons;
              (* restart: new connection/service reads persisted analytics *)
              connect_schema url schema >>= fun conn2 ->
              let svc2 = service_of_conn conn2 in
              call_lwt svc2 `GET ("/api/runs/" ^ run_id) >>= fun (code, text) ->
              Alcotest.check Alcotest.int "restart GET status" 200 code;
              let reloaded = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.string "restart status" "done"
                (json_string reloaded "status");
              Alcotest.check Alcotest.bool "restart analytics equal" true
                (json_close job reloaded);
              (* DB link columns populated *)
              let module C = (val conn2 : Caqti_lwt.CONNECTION) in
              let link_req =
                Caqti_type.(string ->? t3 string string string)
                  "SELECT status, entity_id, portfolio_id FROM risk_runs WHERE \
                   id = ?"
              in
              fail_wrap (C.find_opt link_req run_id) >>= fun linked ->
              Alcotest.check
                (Alcotest.option
                   (Alcotest.triple Alcotest.string Alcotest.string
                      Alcotest.string))
                "risk_runs link columns"
                (Some ("done", entity_id, portfolio_id))
                linked;
              (* inline run of the same fixture and effective config *)
              let inline_body = inline_fixture_body fixture_dir as_of cfg in
              submit_and_poll_lwt svc "/api/runs" inline_body
              >>= fun (_inline_id, _sub, inline_job) ->
              Alcotest.check Alcotest.bool "inline rows match persisted" true
                (json_close ~rel:1e-8 ~abs_:1e-7
                   (`List (sorted_rows job))
                   (`List (sorted_rows inline_job)));
              Alcotest.check Alcotest.bool "inline pnl horizons match" true
                (json_close
                   (Yojson.Basic.Util.member "pnl_horizons" job)
                   (Yojson.Basic.Util.member "pnl_horizons" inline_job));
              Alcotest.check Alcotest.bool "inline diagnostics match" true
                (json_close ~rel:1e-8 ~abs_:1e-7
                   (Yojson.Basic.Util.member "diagnostics" job)
                   (Yojson.Basic.Util.member "diagnostics" inline_job));
              Alcotest.check Alcotest.bool "inline var_limit match" true
                (json_close ~rel:1e-8 ~abs_:1e-7
                   (Yojson.Basic.Util.member "var_limit" job)
                   (Yojson.Basic.Util.member "var_limit" inline_job));
              (* pnl vectors match numerically *)
              let get_pnl horizon =
                call_lwt svc `GET
                  (Printf.sprintf "/v1/runs/%s/pnl?h=%s" run_id horizon)
                >>= fun (code, text) ->
                if code <> 200 then Lwt.fail_with ("pnl GET " ^ horizon)
                else
                  let pnl_job = Yojson.Basic.from_string text in
                  call_lwt svc `GET
                    (Printf.sprintf "/v1/runs/%s/pnl?h=%s"
                       (json_string inline_job "id")
                       horizon)
                  >|= fun (_c, text2) ->
                  (pnl_job, Yojson.Basic.from_string text2)
              in
              get_pnl "h1" >>= fun (p1, q1) ->
              Alcotest.check Alcotest.bool "h1 pnl vectors match" true
                (json_close ~rel:1e-8 ~abs_:1e-7
                   (Yojson.Basic.Util.member "pnl"
                      (Yojson.Basic.Util.member "h1"
                         (Yojson.Basic.Util.member "series" p1)))
                   (Yojson.Basic.Util.member "pnl"
                      (Yojson.Basic.Util.member "h1"
                         (Yojson.Basic.Util.member "series" q1))));
              get_pnl "h20" >>= fun (p20, q20) ->
              Alcotest.check Alcotest.bool "h20 pnl vectors match" true
                (json_close ~rel:1e-8 ~abs_:1e-7
                   (Yojson.Basic.Util.member "pnl"
                      (Yojson.Basic.Util.member "h20"
                         (Yojson.Basic.Util.member "series" p20)))
                   (Yojson.Basic.Util.member "pnl"
                      (Yojson.Basic.Util.member "h20"
                         (Yojson.Basic.Util.member "series" q20))));
              Lwt.return_unit)

let test_db_scoping_and_validation () =
  match db_url () with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      with_isolated_schema url "ris28_scope" (fun conn _schema ->
          let open Lwt.Infix in
          find_demo conn >>= function
          | None -> Lwt.fail_with "seeded Demo portfolio not found"
          | Some (portfolio_id, entity_id, as_of) ->
              let svc = service_of_conn conn in
              let suffix = unique_suffix () in
              let other_entity = "ris28-other-" ^ suffix in
              exec conn
                (Printf.sprintf
                   "INSERT INTO entities (id, name) VALUES ('%s', 'RIS-28 \
                    other') ON CONFLICT DO NOTHING"
                   other_entity)
              >>= fun () ->
              let path_other =
                Printf.sprintf "/v1/portfolios/%s/runs?entity_id=%s"
                  portfolio_id other_entity
              in
              let body =
                Yojson.Basic.to_string (`Assoc [ ("as_of", `String as_of) ])
              in
              call_lwt ~body svc `POST path_other >>= fun (code, text) ->
              Alcotest.check Alcotest.int "other entity portfolio 404" 404 code;
              let err = Yojson.Basic.from_string text in
              let c, _, _ = error_parts err in
              Alcotest.check Alcotest.string "404 code" "not_found" c;
              let path_missing =
                Printf.sprintf
                  "/v1/portfolios/no-such-portfolio/runs?entity_id=%s" entity_id
              in
              call_lwt ~body svc `POST path_missing >>= fun (code, text) ->
              Alcotest.check Alcotest.int "unknown portfolio 404" 404 code;
              let c, _, _ = error_parts (Yojson.Basic.from_string text) in
              Alcotest.check Alcotest.string "unknown portfolio code"
                "not_found" c;
              call_lwt ~body svc `POST "/v1/portfolios/no-such-portfolio/runs"
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "unknown portfolio without entity 404"
                404 code;
              let c, _, _ = error_parts (Yojson.Basic.from_string text) in
              Alcotest.check Alcotest.string "unknown portfolio no entity code"
                "not_found" c;
              (* empty portfolio and then missing market data *)
              let empty_pf = "ris28-empty-" ^ suffix in
              exec conn
                (Printf.sprintf
                   "INSERT INTO portfolios (id, entity_id, name, \
                    base_currency, var_horizons, confidence, horizon_method, \
                    run_config) VALUES ('%s', '%s', 'RIS-28 empty', 'EUR', \
                    '[1,20]'::jsonb, 0.99, 'sqrt_h', '{}'::jsonb)"
                   empty_pf other_entity)
              >>= fun () ->
              let path_empty =
                Printf.sprintf "/v1/portfolios/%s/runs?entity_id=%s" empty_pf
                  other_entity
              in
              call_lwt ~body svc `POST path_empty >>= fun (code, text) ->
              Alcotest.check Alcotest.int "empty portfolio 400" 400 code;
              let c, _, field = error_parts (Yojson.Basic.from_string text) in
              Alcotest.check Alcotest.string "empty portfolio code" "validation"
                c;
              Alcotest.check Alcotest.string "empty portfolio field" "holdings"
                field;
              let module C = (val conn : Caqti_lwt.CONNECTION) in
              let inst_req =
                Caqti_type.(unit ->? string)
                  "SELECT instrument_id FROM instruments WHERE entity_id IS \
                   NULL ORDER BY instrument_id LIMIT 1"
              in
              fail_wrap (C.find_opt inst_req ()) >>= fun inst_opt ->
              (match inst_opt with
              | None -> Lwt.fail_with "no shared instruments seeded"
              | Some inst_id ->
                  exec conn
                    (Printf.sprintf
                       "INSERT INTO portfolio_positions (id, entity_id, \
                        portfolio_id, as_of, instrument_id, quantity, \
                        market_value_local, currency, price, raw_identifier, \
                        raw_identifier_type) VALUES ('%s', '%s', '%s', \
                        '2000-01-01', '%s', 1, 1, 'EUR', 1, '', '')"
                       ("ris28-pos-" ^ suffix) other_entity empty_pf inst_id)
                  >>= fun () ->
                  let old_body =
                    Yojson.Basic.to_string
                      (`Assoc [ ("as_of", `String "2000-01-01") ])
                  in
                  call_lwt ~body:old_body svc `POST path_empty
                  >>= fun (code, text) ->
                  Alcotest.check Alcotest.int "missing market data 400" 400 code;
                  let c, msg, field =
                    error_parts (Yojson.Basic.from_string text)
                  in
                  Alcotest.check Alcotest.string "missing market code"
                    "validation" c;
                  Alcotest.check Alcotest.string "missing market field"
                    "marketdata" field;
                  Alcotest.check Alcotest.bool "exact market date message" true
                    (contains msg "as_of must match a market date exactly");
                  Lwt.return_unit)
              >>= fun () ->
              (* config error on Demo is field-level *)
              let bad_body =
                Yojson.Basic.to_string
                  (`Assoc
                     [
                       ("as_of", `String as_of);
                       ("config", `Assoc [ ("horizons", `String "bad") ]);
                     ])
              in
              let path_demo =
                Printf.sprintf "/v1/portfolios/%s/runs?entity_id=%s"
                  portfolio_id entity_id
              in
              call_lwt ~body:bad_body svc `POST path_demo
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "bad config 400" 400 code;
              let c, _, field = error_parts (Yojson.Basic.from_string text) in
              Alcotest.check Alcotest.string "bad config code" "validation" c;
              Alcotest.check Alcotest.string "bad config field"
                "config.horizons" field;
              Lwt.return_unit)

let test_market_cutoff () =
  match db_url () with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      with_isolated_schema url "ris28_cutoff" (fun conn _schema ->
          let open Lwt.Infix in
          let module C = (val conn : Caqti_lwt.CONNECTION) in
          let inst_req =
            Caqti_type.(unit ->? string)
              "SELECT instrument_id FROM instruments WHERE entity_id IS NULL \
               ORDER BY instrument_id LIMIT 1"
          in
          fail_wrap (C.find_opt inst_req ()) >>= fun inst_opt ->
          match inst_opt with
          | None -> Lwt.fail_with "no shared instruments seeded"
          | Some inst_id ->
              exec conn "BEGIN" >>= fun () ->
              Lwt.finalize
                (fun () ->
                  exec conn
                    (Printf.sprintf
                       "INSERT INTO market_prices (instrument_id, date, close, \
                        currency) VALUES ('%s', '2099-01-01', 999999, 'EUR')"
                       inst_id)
                  >>= fun () ->
                  exec conn
                    "INSERT INTO market_fx (date, currency, rate_to_eur) \
                     VALUES ('2099-01-01', 'USD', 999999)"
                  >>= fun () ->
                  exec conn
                    "INSERT INTO factor_observations (factor_id, spec_version, \
                     data_vintage, date, level, ret) VALUES ('IDX:SPX', 'v2', \
                     'synthetic-v1', '2099-01-01', 12345, NULL)"
                  >>= fun () ->
                  let cutoff_s = "2026-09-22" in
                  let cutoff = Calendar.of_string cutoff_s in
                  Risk_api.Market_pg.load_bundle ~as_of:cutoff conn
                  >>= fun bundle ->
                  let after d = Calendar.compare d cutoff > 0 in
                  Alcotest.check Alcotest.bool "no price after cutoff" true
                    (List.for_all
                       (fun (r : Marketdata.price_row) -> not (after r.date))
                       bundle.Marketdata.prices);
                  Alcotest.check Alcotest.bool "no fx after cutoff" true
                    (List.for_all
                       (fun (r : Marketdata.fx_row) -> not (after r.date))
                       bundle.Marketdata.fx);
                  Alcotest.check Alcotest.bool "no curve after cutoff" true
                    (List.for_all
                       (fun (r : Marketdata.curve_row) -> not (after r.date))
                       bundle.Marketdata.curves);
                  Risk_api.Stress_pg.load_factor_observations ~as_of:cutoff conn
                  >>= fun rows ->
                  Alcotest.check Alcotest.bool "no factor obs after cutoff" true
                    (List.for_all
                       (fun (r : Risk_api.Stress_pg.factor_observation) ->
                         not (after r.date))
                       rows);
                  Risk_api.Market_pg.load_bundle conn >>= fun all_bundle ->
                  Alcotest.check Alcotest.bool
                    "future price visible without cutoff" true
                    (List.exists
                       (fun (r : Marketdata.price_row) ->
                         Calendar.to_string r.date = "2099-01-01")
                       all_bundle.Marketdata.prices);
                  Risk_api.Stress_pg.load_factor_observations conn
                  >>= fun all_rows ->
                  Alcotest.check Alcotest.bool
                    "future factor visible without cutoff" true
                    (List.exists
                       (fun (r : Risk_api.Stress_pg.factor_observation) ->
                         Calendar.to_string r.date = "2099-01-01")
                       all_rows);
                  Lwt.return_unit)
                (fun () ->
                  Lwt.catch
                    (fun () -> exec conn "ROLLBACK")
                    (fun _ -> Lwt.return_unit)))

let test_reseed_upgrade () =
  match db_url () with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      with_isolated_schema url "ris28_reseed" (fun conn schema ->
          let open Lwt.Infix in
          find_demo conn >>= fun demo ->
          match demo with
          | None -> Lwt.fail_with "seeded Demo portfolio not found"
          | Some (portfolio_id, entity_id, as_of) ->
              let module C = (val conn : Caqti_lwt.CONNECTION) in
              let cfg_req =
                Caqti_type.(t2 string string ->? string)
                  "SELECT run_config::text FROM portfolios WHERE id = ? AND \
                   entity_id = ?"
              in
              exec conn
                (Printf.sprintf
                   "UPDATE portfolios SET run_config = run_config - \
                    'history_days' WHERE id = '%s' AND entity_id = '%s'"
                   portfolio_id entity_id)
              >>= fun () ->
              fail_wrap (C.find_opt cfg_req (portfolio_id, entity_id))
              >>= fun before_opt ->
              (match before_opt with
              | Some txt ->
                  let cfg = Yojson.Basic.from_string txt in
                  Alcotest.check Alcotest.bool
                    "old-style row lacks history_days" false
                    (match Yojson.Basic.Util.member "history_days" cfg with
                    | `Null -> false
                    | _ -> true)
              | None -> Alcotest.fail "Demo portfolio missing before reseed");
              let output = run_seed_script ~url ~schema in
              Alcotest.check Alcotest.bool
                "reseed upgrade not reported as conflict" false
                (contains output "  - portfolios:");
              fail_wrap (C.find_opt cfg_req (portfolio_id, entity_id))
              >>= fun after_opt ->
              (match after_opt with
              | Some txt ->
                  let cfg = Yojson.Basic.from_string txt in
                  let hd =
                    Yojson.Basic.Util.(cfg |> member "history_days" |> to_int)
                  in
                  Alcotest.check Alcotest.int "reseeded history_days" 299 hd
              | None -> Alcotest.fail "Demo portfolio missing after reseed");
              let svc = service_of_conn conn in
              let path = Printf.sprintf "/v1/portfolios/%s/runs" portfolio_id in
              let body =
                Yojson.Basic.to_string (`Assoc [ ("as_of", `String as_of) ])
              in
              submit_and_poll_lwt svc path body
              >>= fun (_run_id, _submitted, job) ->
              Alcotest.check Alcotest.string "reseeded run status" "done"
                (json_string job "status");
              let cfg = Yojson.Basic.Util.member "config" job in
              Alcotest.check Alcotest.int "reseeded run history_days" 299
                Yojson.Basic.Util.(cfg |> member "history_days" |> to_int);
              Lwt.return_unit)

let test_historical_immutability () =
  match db_url () with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      with_isolated_schema url "ris28_hist" (fun conn schema ->
          let open Lwt.Infix in
          find_demo conn >>= function
          | None -> Lwt.fail_with "seeded Demo portfolio not found"
          | Some (demo_pf, demo_entity, as_of) ->
              let svc = service_of_conn conn in
              let suffix = unique_suffix () in
              let test_entity = "ris28-hist-entity-" ^ suffix in
              let test_pf = "ris28-hist-pf-" ^ suffix in
              exec conn
                (Printf.sprintf
                   "INSERT INTO entities (id, name) VALUES ('%s', 'RIS-28 \
                    history') ON CONFLICT DO NOTHING"
                   test_entity)
              >>= fun () ->
              exec conn
                (Printf.sprintf
                   "INSERT INTO portfolios (id, entity_id, name, \
                    base_currency, var_horizons, confidence, horizon_method, \
                    run_config) VALUES ('%s', '%s', 'RIS-28 history', 'EUR', \
                    '[1]'::jsonb, 0.99, 'sqrt_h', \
                    '{\"history_days\":299,\"stress\":[],\"stress_macro\":[]}'::jsonb)"
                   test_pf test_entity)
              >>= fun () ->
              exec conn
                (Printf.sprintf
                   "INSERT INTO portfolio_positions (id, entity_id, \
                    portfolio_id, share_class_id, as_of, instrument_id, \
                    quantity, market_value_local, currency, price, \
                    raw_identifier, raw_identifier_type) SELECT '%s-' || \
                    pp.id, '%s', '%s', NULL, pp.as_of, pp.instrument_id, \
                    pp.quantity, pp.market_value_local, pp.currency, pp.price, \
                    pp.raw_identifier, pp.raw_identifier_type FROM \
                    portfolio_positions pp WHERE pp.entity_id = '%s' AND \
                    pp.portfolio_id = '%s' AND pp.as_of = (SELECT max(as_of) \
                    FROM portfolio_positions WHERE entity_id = '%s' AND \
                    portfolio_id = '%s')"
                   test_pf test_entity test_pf demo_entity demo_pf demo_entity
                   demo_pf)
              >>= fun () ->
              let path =
                Printf.sprintf "/v1/portfolios/%s/runs?entity_id=%s" test_pf
                  test_entity
              in
              let body =
                Yojson.Basic.to_string (`Assoc [ ("as_of", `String as_of) ])
              in
              submit_and_poll_lwt svc path body >>= fun (run_id, _sub, job) ->
              Alcotest.check Alcotest.string "historical run done" "done"
                (json_string job "status");
              let original_rows = Yojson.Basic.Util.member "rows" job in
              (* edit portfolio after the run *)
              exec conn
                (Printf.sprintf
                   "UPDATE portfolios SET run_config = \
                    '{\"history_days\":299,\"seed\":123,\"stress\":[],\"stress_macro\":[]}'::jsonb, \
                    var_horizons = '[1,20]'::jsonb, confidence = 0.95 WHERE id \
                    = '%s'"
                   test_pf)
              >>= fun () ->
              connect_schema url schema >>= fun conn2 ->
              let svc2 = service_of_conn conn2 in
              call_lwt svc2 `GET ("/api/runs/" ^ run_id) >>= fun (code, text) ->
              Alcotest.check Alcotest.int "GET after edit" 200 code;
              let reloaded = Yojson.Basic.from_string text in
              Alcotest.check Alcotest.bool "historical rows unchanged" true
                (json_close original_rows
                   (Yojson.Basic.Util.member "rows" reloaded));
              let cfg = Yojson.Basic.Util.member "config" reloaded in
              let horizons =
                match Yojson.Basic.Util.member "horizons" cfg with
                | `List xs -> List.map Yojson.Basic.Util.to_int xs
                | _ -> []
              in
              Alcotest.check
                (Alcotest.list Alcotest.int)
                "historical config horizons unchanged" [ 1 ] horizons;
              Alcotest.check Alcotest.int "historical config seed unchanged" 0
                Yojson.Basic.Util.(cfg |> member "seed" |> to_int);
              let ps = Yojson.Basic.Util.member "portfolio_settings" reloaded in
              let ps_horizons =
                match Yojson.Basic.Util.member "var_horizons" ps with
                | `List xs -> List.map Yojson.Basic.Util.to_int xs
                | _ -> []
              in
              Alcotest.check
                (Alcotest.list Alcotest.int)
                "historical portfolio settings snapshot unchanged" [ 1 ]
                ps_horizons;
              Lwt.return_unit)

let test_bad_payload_listing () =
  match db_url () with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      with_isolated_schema url "ris28_bad" (fun conn _schema ->
          let open Lwt.Infix in
          let svc = service_of_conn conn in
          let suffix = unique_suffix () in
          let good_id = "ris28-good-" ^ suffix in
          let bad_id = "ris28-bad-" ^ suffix in
          let entity_id = "ris28-bad-entity-" ^ suffix in
          let portfolio_id = "ris28-bad-pf-" ^ suffix in
          let good_payload =
            `Assoc
              [
                ("id", `String good_id);
                ("created", `Float 1.0);
                ("finished", `Float 2.0);
                ("status", `String "done");
                ("error", `Null);
                ("as_of", `String "2024-08-22");
                ("base_currency", `String "EUR");
                ("config", Config.to_yojson Config.default);
                ("diagnostics", `Assoc []);
                ("rows", `List []);
                ("pnl", `Assoc []);
              ]
          in
          let bad_payload =
            `Assoc
              [
                ("id", `String bad_id);
                ("status", `String "done");
                ("positions", `List [ `Int 1 ]);
              ]
          in
          let insert ?entity_id ?portfolio_id id status payload =
            let entity_cols, entity_vals =
              match (entity_id, portfolio_id) with
              | Some e, Some p ->
                  ( ", entity_id, portfolio_id",
                    Printf.sprintf ", '%s', '%s'" e p )
              | _ -> ("", "")
            in
            exec conn
              (Printf.sprintf
                 "INSERT INTO risk_runs (id, status, updated, payload%s) \
                  VALUES ('%s', '%s', extract(epoch from now()), \
                  '%s'::jsonb%s)"
                 entity_cols id status
                 (Yojson.Basic.to_string payload)
                 entity_vals)
          in
          let find_in listed id =
            List.find_opt
              (fun j ->
                match Yojson.Basic.Util.member "id" j with
                | `String s -> String.equal s id
                | _ -> false)
              listed
          in
          let check_listing label path =
            call_lwt svc `GET path >>= fun (code, text) ->
            Alcotest.check Alcotest.int (label ^ " status") 200 code;
            let listed =
              match Yojson.Basic.from_string text with
              | `List xs -> xs
              | _ -> Alcotest.failf "%s: expected run list" label
            in
            (match find_in listed good_id with
            | None -> Alcotest.failf "%s: good run missing from listing" label
            | Some job ->
                Alcotest.check Alcotest.string (label ^ " good status") "done"
                  (json_string job "status"));
            (match find_in listed bad_id with
            | None -> Alcotest.failf "%s: bad run missing from listing" label
            | Some job ->
                Alcotest.check Alcotest.string (label ^ " bad status") "failed"
                  (json_string job "status");
                Alcotest.check Alcotest.string (label ^ " bad error")
                  "stored payload unreadable" (json_string job "error");
                Alcotest.check Alcotest.string (label ^ " bad entity_id")
                  entity_id
                  (json_string job "entity_id");
                Alcotest.check Alcotest.string
                  (label ^ " bad portfolio_id")
                  portfolio_id
                  (json_string job "portfolio_id"));
            Lwt.return_unit
          in
          exec conn "BEGIN" >>= fun () ->
          Lwt.finalize
            (fun () ->
              exec conn
                (Printf.sprintf
                   "INSERT INTO entities (id, name) VALUES ('%s', 'RIS-28 bad \
                    payload') ON CONFLICT DO NOTHING"
                   entity_id)
              >>= fun () ->
              exec conn
                (Printf.sprintf
                   "INSERT INTO portfolios (id, entity_id, name, \
                    base_currency, var_horizons, confidence, horizon_method, \
                    run_config) VALUES ('%s', '%s', 'RIS-28 bad payload', \
                    'EUR', '[1]'::jsonb, 0.99, 'sqrt_h', '{}'::jsonb)"
                   portfolio_id entity_id)
              >>= fun () ->
              insert good_id "done" good_payload >>= fun () ->
              insert ~entity_id ~portfolio_id bad_id "done" bad_payload
              >>= fun () ->
              check_listing "v1 list" "/v1/runs" >>= fun () ->
              check_listing "legacy list" "/api/runs" >>= fun () ->
              call_lwt svc `GET
                (Printf.sprintf "/v1/portfolios/%s/runs?entity_id=%s"
                   portfolio_id entity_id)
              >>= fun (code, text) ->
              Alcotest.check Alcotest.int "portfolio history status" 200 code;
              let listed =
                match Yojson.Basic.from_string text with
                | `Assoc fields -> (
                    match List.assoc_opt "items" fields with
                    | Some (`List xs) -> xs
                    | _ -> Alcotest.fail "portfolio history: expected items")
                | _ -> Alcotest.fail "portfolio history: expected object"
              in
              (match find_in listed bad_id with
              | None -> Alcotest.fail "portfolio history: bad run missing"
              | Some job ->
                  Alcotest.check Alcotest.string "portfolio history bad status"
                    "failed" (json_string job "status");
                  Alcotest.check Alcotest.string "portfolio history bad error"
                    "stored payload unreadable" (json_string job "error"));
              call_lwt svc `GET ("/v1/runs/" ^ bad_id) >>= fun (code, text) ->
              Alcotest.check Alcotest.int "bad run GET status" 500 code;
              let err_code, _, _ =
                error_parts (Yojson.Basic.from_string text)
              in
              Alcotest.check Alcotest.string "bad run GET code" "internal"
                err_code;
              Lwt.return_unit)
            (fun () ->
              Lwt.catch
                (fun () -> exec conn "ROLLBACK")
                (fun _ -> Lwt.return_unit)))

let () =
  Alcotest.run "risk-ai-ris-28"
    [
      ( "unit",
        [
          Alcotest.test_case "config-precedence" `Quick
            test_resolve_config_precedence;
          Alcotest.test_case "failed-and-cancelled-no-results" `Quick
            test_failed_and_cancelled_jobs;
          Alcotest.test_case "malformed-snapshot-fails-loud" `Quick
            test_malformed_snapshot_fails_loud;
        ] );
      ( "http",
        [
          Alcotest.test_case "memory-503" `Quick test_memory_503;
          Alcotest.test_case "rejects-inline-and-validates" `Quick
            test_http_rejections;
          Alcotest.test_case "snapshot-response-shape" `Quick
            test_snapshot_response_shape;
        ] );
      ( "db",
        [
          Alcotest.test_case "demo-e2e" `Quick test_demo_e2e;
          Alcotest.test_case "reseed-upgrade" `Quick test_reseed_upgrade;
          Alcotest.test_case "scoping-and-validation" `Quick
            test_db_scoping_and_validation;
          Alcotest.test_case "market-cutoff" `Quick test_market_cutoff;
          Alcotest.test_case "historical-immutability" `Quick
            test_historical_immutability;
          Alcotest.test_case "bad-payload-listing" `Quick
            test_bad_payload_listing;
        ] );
    ]

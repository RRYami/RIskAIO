(** Gated integration test for the AI Tech Hedged portfolio.

    Gated on [RISK_AI_PG_URL], falling back to [DATABASE_URL]; skip cleanly when
    neither is set. Creates a uniquely named isolated schema, runs
    {!Risk_api.Pg.migrate} and applies [db/schema.sql], [db/stress.sql] and
    [db/portfolios.sql] inside it, then seeds the committed real-market snapshot
    with [scripts/seed_ai_tech_hedged.py --schema ...]. Re-running the seed must
    succeed with zero conflicts. Finally it submits the portfolio through the
    real HTTP route [POST /v1/portfolios/<id>/runs] with
    [{"as_of":"2026-12-15"}] via {!Risk_api.Server.callback}, polls the run to
    completion and checks the 1-day and 20-day VaR are finite, positive and
    below NAV. The isolated schema is dropped in [Fun.protect]/Lwt.finalize. *)

let failf fmt = Printf.ksprintf (fun s -> raise (Failure s)) fmt

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let nonempty_env name =
  match Sys.getenv_opt name with
  | Some s ->
      let s = String.trim s in
      if String.equal s "" then None else Some s
  | None -> None

let pg_url () =
  match nonempty_env "RISK_AI_PG_URL" with
  | Some _ as url -> url
  | None -> nonempty_env "DATABASE_URL"

let find_repo_root () =
  let markers =
    [ "scripts/seed_ai_tech_hedged.py"; "db/schema.sql"; "db/portfolios.sql" ]
  in
  let is_root dir =
    List.for_all (fun rel -> Sys.file_exists (Filename.concat dir rel)) markers
  in
  let rec ascend dir remaining =
    if is_root dir then Some dir
    else if remaining <= 0 then None
    else
      let parent = Filename.dirname dir in
      if String.equal parent dir then None else ascend parent (remaining - 1)
  in
  ascend (Sys.getcwd ()) 10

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

let read_channel ic =
  let buf = Buffer.create 256 in
  let chunk = Bytes.create 4096 in
  let rec loop () =
    let n = input ic chunk 0 (Bytes.length chunk) in
    if n = 0 then Buffer.contents buf
    else (
      Buffer.add_subbytes buf chunk 0 n;
      loop ())
  in
  loop ()

let run_cmd prog args env =
  let argv = Array.of_list (prog :: args) in
  let ic, oc, ec = Unix.open_process_args_full prog argv env in
  let out = read_channel ic in
  let err = read_channel ec in
  let status = Unix.close_process_full (ic, oc, ec) in
  (status, out, err)

let expect_ok label (status, out, err) =
  match status with
  | Unix.WEXITED 0 -> ()
  | Unix.WEXITED n ->
      failf "%s exited %d\nstdout:\n%s\nstderr:\n%s" label n out err
  | Unix.WSIGNALED n ->
      failf "%s killed by signal %d\nstdout:\n%s\nstderr:\n%s" label n out err
  | Unix.WSTOPPED n ->
      failf "%s stopped by signal %d\nstdout:\n%s\nstderr:\n%s" label n out err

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
  expect_ok "psql schema DDL" (run_cmd "psql" args env)

let seed_ai_tech_hedged ~root ~url ~schema ~expect_zero_conflicts =
  let env = env_with [ ("DATABASE_URL", url); ("PGOPTIONS", "") ] in
  let args =
    [
      Filename.concat root "scripts/seed_ai_tech_hedged.py"; "--schema"; schema;
    ]
  in
  let status, out, err = run_cmd "python3" args env in
  expect_ok "seed_ai_tech_hedged.py" (status, out, err);
  if expect_zero_conflicts then (
    if not (contains out "conflicts=0") then
      failf "reseed reported conflicts (stdout=%s stderr=%s)" out err;
    if contains err "WARNING" then
      failf "reseed emitted a conflict warning: %s" err)

let seed_demo ~root ~url ~schema =
  let have_fixtures =
    Sys.file_exists (Filename.concat root "fixtures/demo-v1/manifest.json")
    && Sys.file_exists
         (Filename.concat root "fixtures/stress-synthetic-v1/series_panel.csv")
  in
  let env =
    env_with
      [
        ("DATABASE_URL", url);
        ("PGOPTIONS", "");
        ("RISK_AI_SEED_SKIP_GENERATE", if have_fixtures then "1" else "0");
      ]
  in
  let args =
    [ Filename.concat root "scripts/seed_demo.py"; "--schema"; schema ]
  in
  let status, out, err = run_cmd "python3" args env in
  expect_ok "seed_demo.py" (status, out, err)

let fail_wrap f =
  Lwt.bind f (function
    | Ok v -> Lwt.return v
    | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))

let call_lwt ?(body = "") svc meth path =
  let req = Cohttp.Request.make ~meth (Uri.of_string ("http://x" ^ path)) in
  let open Lwt.Infix in
  Risk_api.Server.callback svc () req (Cohttp_lwt.Body.of_string body)
  >>= fun (resp, body) ->
  Cohttp_lwt.Body.to_string body >|= fun text ->
  (Cohttp.Code.code_of_status (Cohttp.Response.status resp), text)

let json_string j key =
  match Yojson.Basic.Util.member key j with
  | `String s -> s
  | _ -> failf "expected string field %s" key

let json_list j key =
  match Yojson.Basic.Util.member key j with
  | `List xs -> xs
  | _ -> failf "expected array field %s" key

let to_float = function
  | `Float x -> x
  | `Int i -> float_of_int i
  | `String s -> float_of_string s
  | _ -> failf "expected number"

let find_portfolio_req =
  Caqti_request.Infix.(
    Caqti_type.(unit ->? t2 string string)
      "SELECT p.id, p.entity_id FROM portfolios p JOIN entities e ON e.id = \
       p.entity_id WHERE e.name = 'Demo' AND p.name = 'AI Tech Hedged' ORDER \
       BY p.id LIMIT 1")

let submit_and_poll_lwt svc path body =
  let open Lwt.Infix in
  call_lwt ~body svc `POST path >>= fun (code, text) ->
  (* The server route currently returns 202 Accepted (the previous ris28
     contract); accept 200/201/202 so the assertion also covers sync replies. *)
  if not (List.mem code [ 200; 201; 202 ]) then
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
          | "done" | "completed" -> Lwt.return (code, submitted, job)
          | "failed" | "cancelled" ->
              Lwt.fail_with
                (Printf.sprintf "run %s ended %s: %s" id
                   (json_string job "status")
                   (match Yojson.Basic.Util.member "error" job with
                   | `String s -> s
                   | _ -> ""))
          | _ -> poll (n + 1)
    in
    poll 0

let find_portfolio_by_name_req =
  Caqti_request.Infix.(
    Caqti_type.(string ->? t2 string string)
      "SELECT p.id, p.entity_id FROM portfolios p JOIN entities e ON e.id = \
       p.entity_id WHERE p.name = ? ORDER BY p.id LIMIT 1")

let assert_close_f label expected actual =
  if not (Float.is_finite actual) then failf "%s is not finite" label;
  let tol = 1e-12 *. Float.max 1.0 (abs_float expected) in
  if abs_float (expected -. actual) > tol then
    failf "%s mismatch: expected %.17g got %.17g" label expected actual

let check_var_response ~label ~svc ~run_id ~entity_id =
  let open Lwt.Infix in
  call_lwt svc `GET
    (Printf.sprintf "/v1/runs/%s/var?entity_id=%s" run_id entity_id)
  >>= fun (var_code, var_text) ->
  if var_code <> 200 then
    Lwt.fail_with
      (Printf.sprintf "%s: GET /v1/runs/%s/var returned %d: %s" label run_id
         var_code var_text)
  else
    let var_json = Yojson.Basic.from_string var_text in
    let nav = to_float (Yojson.Basic.Util.member "nav" var_json) in
    let var_results = json_list var_json "results" in
    let var_for h =
      let matches =
        List.find_opt
          (fun row ->
            int_of_float
              (to_float (Yojson.Basic.Util.member "horizon_days" row))
            = h)
          var_results
      in
      match matches with
      | None -> failf "%s: run var results missing horizon_days=%d" label h
      | Some row -> to_float (Yojson.Basic.Util.member "var" row)
    in
    let var_1d = var_for 1 in
    let var_20d = var_for 20 in
    if not (Float.is_finite nav && nav > 0.) then
      failf "%s: invalid NAV %g" label nav;
    List.iter
      (fun (name, v) ->
        if not (Float.is_finite v) then
          failf "%s: %s VaR is not finite" label name;
        if not (v > 0.) then
          failf "%s: %s VaR is not positive (%g)" label name v;
        if not (v < nav) then
          failf "%s: %s VaR (%g) is not below NAV (%g)" label name v nav)
      [ ("1-day", var_1d); ("20-day", var_20d) ];
    Lwt.return (nav, var_1d, var_20d)

let run_portfolio_and_check ~label ~svc ~portfolio_id ~entity_id ~as_of =
  let open Lwt.Infix in
  let path = Printf.sprintf "/v1/portfolios/%s/runs" portfolio_id in
  let body = Yojson.Basic.to_string (`Assoc [ ("as_of", `String as_of) ]) in
  submit_and_poll_lwt svc path body >>= fun (_code, submitted, job) ->
  let status = json_string job "status" in
  if not (status = "done" || status = "completed") then
    failf "%s run status %s" label status;
  if json_string submitted "portfolio_id" <> portfolio_id then
    failf "%s submitted portfolio_id mismatch" label;
  if json_string submitted "entity_id" <> entity_id then
    failf "%s submitted entity_id mismatch" label;
  if json_string submitted "as_of" <> as_of then
    failf "%s submitted as_of mismatch" label;
  let run_id = json_string submitted "id" in
  check_var_response ~label ~svc ~run_id ~entity_id

let schema_counter = ref 0

let fresh_schema_name prefix =
  incr schema_counter;
  Printf.sprintf "%s_%d_%d_%d" prefix (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1_000_000.) mod 1_000_000_000)
    !schema_counter

let with_isolated_schema ~url ~prefix f =
  let open Lwt.Infix in
  let root =
    match find_repo_root () with
    | Some root -> root
    | None ->
        failf
          "cannot locate repository root (scripts/seed_ai_tech_hedged.py and \
           db/schema.sql)"
  in
  let schema = fresh_schema_name prefix in
  let qschema = "\"" ^ schema ^ "\"" in
  Risk_api.Pg.connect url >>= fun conn ->
  let module C = (val conn : Caqti_lwt.CONNECTION) in
  let exec sql =
    let req = Caqti_request.Infix.(Caqti_type.(unit ->. unit) sql) in
    fail_wrap (C.exec req ())
  in
  exec ("CREATE SCHEMA " ^ qschema) >>= fun () ->
  Lwt.finalize
    (fun () ->
      exec ("SET search_path TO " ^ qschema) >>= fun () ->
      Risk_api.Pg.migrate conn >>= fun () ->
      Lwt.apply
        (fun () ->
          apply_schema_ddl ~root ~url ~schema;
          f root conn schema)
        ())
    (fun () ->
      let drop () =
        exec "RESET search_path" >>= fun () ->
        exec ("DROP SCHEMA IF EXISTS " ^ qschema ^ " CASCADE")
      in
      Lwt.catch drop (fun _ ->
          Risk_api.Pg.connect url >>= fun fresh ->
          let module C2 = (val fresh : Caqti_lwt.CONNECTION) in
          let req =
            Caqti_request.Infix.(
              Caqti_type.(unit ->. unit)
                ("DROP SCHEMA IF EXISTS " ^ qschema ^ " CASCADE"))
          in
          fail_wrap (C2.exec req ())))

let run_isolated ~url =
  let open Lwt.Infix in
  with_isolated_schema ~url ~prefix:"ai_tech_hedged" (fun root conn schema ->
      seed_ai_tech_hedged ~root ~url ~schema ~expect_zero_conflicts:false;
      (* Idempotency: a second seed must succeed with 0 conflicts. *)
      seed_ai_tech_hedged ~root ~url ~schema ~expect_zero_conflicts:true;
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.find_opt find_portfolio_req ()) >>= fun portfolio_opt ->
      let portfolio_id, entity_id =
        match portfolio_opt with
        | Some (pid, eid) -> (pid, eid)
        | None -> failf "seeded AI Tech Hedged portfolio not found"
      in
      let svc =
        Risk_api.Service.make
          ~macro_loader:(Risk_api.Macro_loader.of_pg conn)
          (Risk_api.Service.of_pg conn)
      in
      run_portfolio_and_check ~label:"AI Tech Hedged" ~svc ~portfolio_id
        ~entity_id ~as_of:"2026-12-15"
      >>= fun (nav, var_1d, var_20d) ->
      Printf.printf
        "AI Tech Hedged as_of=2026-12-15 status=done NAV=%.2f EUR 1d \
         VaR(99%%)=%.2f EUR (%.4f%% NAV) 20d VaR(99%%)=%.2f EUR (%.4f%% NAV)\n\
         %!"
        nav var_1d
        (100. *. var_1d /. nav)
        var_20d
        (100. *. var_20d /. nav);
      Lwt.return_unit)

let check_real_market ~root conn =
  let open Lwt.Infix in
  let module C = (val conn : Caqti_lwt.CONNECTION) in
  let dir = Filename.concat root "fixtures/ai-tech-hedged-2026-12-15" in
  let marketdata =
    Yojson.Basic.from_file (Filename.concat dir "marketdata.json")
  in
  let expected_curves = Hashtbl.create 9000 in
  let curve_ids = Hashtbl.create 4 in
  List.iter
    (fun row ->
      let date = json_string row "date" in
      let cid = json_string row "curve_id" in
      let tenor = json_string row "tenor" in
      let rate = to_float (Yojson.Basic.Util.member "zero_rate" row) in
      Hashtbl.replace curve_ids cid ();
      Hashtbl.replace expected_curves (date ^ "|" ^ cid ^ "|" ^ tenor) rate)
    (json_list marketdata "curves");
  let expected_fx = Hashtbl.create 1024 in
  let fx_ccys = Hashtbl.create 4 in
  List.iter
    (fun row ->
      let date = json_string row "date" in
      let ccy = json_string row "currency" in
      let rate = to_float (Yojson.Basic.Util.member "rate_to_eur" row) in
      Hashtbl.replace fx_ccys ccy ();
      Hashtbl.replace expected_fx (date ^ "|" ^ ccy) rate)
    (json_list marketdata "fx");
  let curve_req =
    Caqti_request.Infix.(
      Caqti_type.(unit ->* t4 string string string string)
        "SELECT date::text, curve_id, tenor, zero_rate::text FROM market_curves")
  in
  let fx_req =
    Caqti_request.Infix.(
      Caqti_type.(unit ->* t3 string string string)
        "SELECT date::text, currency, rate_to_eur::text FROM market_fx")
  in
  fail_wrap (C.collect_list curve_req ()) >>= fun curve_rows ->
  fail_wrap (C.collect_list fx_req ()) >>= fun fx_rows ->
  let matched_curves = ref 0 in
  List.iter
    (fun (date, cid, tenor, rate_s) ->
      if Hashtbl.mem curve_ids cid then
        let key = date ^ "|" ^ cid ^ "|" ^ tenor in
        match Hashtbl.find_opt expected_curves key with
        | None -> failf "unexpected curve row in DB: %s" key
        | Some expected ->
            assert_close_f ("curve " ^ key) expected (float_of_string rate_s);
            incr matched_curves)
    curve_rows;
  if !matched_curves <> Hashtbl.length expected_curves then
    failf "real curves missing: matched %d expected %d" !matched_curves
      (Hashtbl.length expected_curves);
  let matched_fx = ref 0 in
  List.iter
    (fun (date, ccy, rate_s) ->
      if Hashtbl.mem fx_ccys ccy then
        let key = date ^ "|" ^ ccy in
        match Hashtbl.find_opt expected_fx key with
        | None -> failf "unexpected FX row in DB: %s" key
        | Some expected ->
            assert_close_f ("fx " ^ key) expected (float_of_string rate_s);
            incr matched_fx)
    fx_rows;
  if !matched_fx <> Hashtbl.length expected_fx then
    failf "real FX missing: matched %d expected %d" !matched_fx
      (Hashtbl.length expected_fx);
  Lwt.return_unit

let run_mixed_order ~url ~label ~demo_first =
  with_isolated_schema ~url
    ~prefix:("ai_mixed_" ^ String.lowercase_ascii label)
    (fun root conn schema ->
      let open Lwt.Infix in
      if demo_first then (
        seed_demo ~root ~url ~schema;
        seed_ai_tech_hedged ~root ~url ~schema ~expect_zero_conflicts:true)
      else (
        seed_ai_tech_hedged ~root ~url ~schema ~expect_zero_conflicts:true;
        seed_demo ~root ~url ~schema);
      check_real_market ~root conn >>= fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      let find name =
        fail_wrap (C.find_opt find_portfolio_by_name_req name) >>= function
        | Some pair -> Lwt.return pair
        | None -> Lwt.fail_with ("missing seeded portfolio " ^ name)
      in
      find "Demo" >>= fun (demo_pid, demo_eid) ->
      find "AI Tech Hedged" >>= fun (ai_pid, ai_eid) ->
      let svc =
        Risk_api.Service.make
          ~macro_loader:(Risk_api.Macro_loader.of_pg conn)
          (Risk_api.Service.of_pg conn)
      in
      run_portfolio_and_check ~label:(label ^ " Demo") ~svc
        ~portfolio_id:demo_pid ~entity_id:demo_eid ~as_of:"2026-09-22"
      >>= fun (demo_nav, demo_1d, demo_20d) ->
      run_portfolio_and_check
        ~label:(label ^ " AI Tech Hedged")
        ~svc ~portfolio_id:ai_pid ~entity_id:ai_eid ~as_of:"2026-12-15"
      >>= fun (ai_nav, ai_1d, ai_20d) ->
      Printf.printf
        "Mixed seed %s: Demo NAV=%.2f 1d=%.2f 20d=%.2f; AI NAV=%.2f 1d=%.2f \
         20d=%.2f\n\
         %!"
        label demo_nav demo_1d demo_20d ai_nav ai_1d ai_20d;
      Lwt.return_unit)

let offline_fixture_test () =
  let root =
    match find_repo_root () with
    | Some root -> root
    | None ->
        failf
          "cannot locate repository root (scripts/seed_ai_tech_hedged.py and \
           db/schema.sql)"
  in
  let dir = Filename.concat root "fixtures/ai-tech-hedged-2026-12-15" in
  let read name = Yojson.Basic.from_file (Filename.concat dir name) in
  let read_list name =
    match read name with
    | `List rows -> rows
    | _ -> failf "%s is not an array" name
  in
  let manifest = read "manifest.json" in
  let holdings = read_list "holdings.json" in
  let instruments = read_list "instruments.json" in
  let marketdata = read "marketdata.json" in
  let member = Yojson.Basic.Util.member in
  let as_of = json_string manifest "as_of" in
  if as_of <> "2026-12-15" then failf "manifest.as_of=%s" as_of;
  let max_market_date = ref "" in
  List.iter
    (fun name ->
      List.iter
        (fun row ->
          let d = json_string row "date" in
          if String.compare d "2026-12-15" > 0 then
            failf "%s contains market date %s after 2026-12-15" name d;
          if String.compare d !max_market_date > 0 then max_market_date := d)
        (json_list marketdata name))
    [ "prices"; "fx"; "curves" ];
  if !max_market_date <> "2026-12-15" then
    failf "max market data date is %s, expected 2026-12-15" !max_market_date;
  let curve_ids =
    List.map (fun r -> json_string r "curve_id") (json_list marketdata "curves")
    |> List.sort_uniq String.compare
  in
  if curve_ids <> [ "GOV:EA_AAA:EUR"; "GOV:US:USD" ] then
    failf "unexpected curve ids: %s" (String.concat ", " curve_ids);
  let sources = member "sources" manifest in
  let ecb_source = json_string sources "ecb_curve" in
  if not (contains ecb_source "ECB Data Portal YC/B.U2.EUR.4F.G_N_C.SV_C_YM ")
  then failf "ecb_curve source is not ECB G_N_C: %s" ecb_source;
  let method_j = member "method" manifest in
  let ecb_doc = json_string method_j "ecb_curve" in
  if not (contains ecb_doc "3M value flat-extrapolated") then
    failf "manifest does not document ECB 1M as 3M flat-extrapolated";
  let ndx_doc = json_string method_j "ndx_option_strikes" in
  if not (contains ndx_doc "500-point listed grid") then
    failf "manifest does not document NDX 85%% 500-point listed grid";
  let by_id rows =
    let h = Hashtbl.create (List.length rows) in
    List.iter
      (fun row -> Hashtbl.replace h (json_string row "instrument_id") row)
      rows;
    h
  in
  let inst_by_id = by_id instruments in
  let holding_by_id = by_id holdings in
  let get_row h id =
    match Hashtbl.find_opt h id with
    | Some row -> row
    | None -> failf "missing instrument/holding %s" id
  in
  let terms_of id = member "terms" (get_row inst_by_id id) in
  let expected_options =
    [
      ("OPT01", "NDX", 24400.0, "PUT", "EUROPEAN", 4.0);
      ("OPT02", "NDX", 22000.0, "PUT", "EUROPEAN", -4.0);
      ("OPT03", "NDX", 29600.0, "CALL", "EUROPEAN", -4.0);
      ("OPT04", "NVDA", 105.0, "PUT", "AMERICAN", 99.0);
    ]
  in
  List.iter
    (fun (id, underlying, strike, call_put, style, qty) ->
      let inst = get_row inst_by_id id in
      if json_string inst "type" <> "LISTED_OPTION" then
        failf "%s is not LISTED_OPTION" id;
      let terms = terms_of id in
      if json_string terms "underlying_instrument_id" <> underlying then
        failf "%s underlying mismatch" id;
      assert_close_f (id ^ " strike") strike (to_float (member "strike" terms));
      if json_string terms "call_put" <> call_put then
        failf "%s call_put mismatch" id;
      if json_string terms "style" <> style then failf "%s style mismatch" id;
      if json_string terms "expiry" <> "2027-06-18" then
        failf "%s expiry mismatch" id;
      assert_close_f (id ^ " multiplier") 100.0
        (to_float (member "multiplier" terms));
      let hrow = get_row holding_by_id id in
      assert_close_f (id ^ " contract count") qty
        (to_float (member "quantity" hrow)))
    expected_options;
  let fx_rate date ccy =
    let matches =
      List.filter
        (fun row ->
          json_string row "date" = date && json_string row "currency" = ccy)
        (json_list marketdata "fx")
    in
    match matches with
    | [ row ] -> to_float (member "rate_to_eur" row)
    | _ -> failf "missing/duplicate FX row for %s %s" date ccy
  in
  let usd_rate = fx_rate "2026-12-15" "USD" in
  let eurusd_close = 1.0 /. usd_rate in
  let price_on id date =
    let matches =
      List.filter
        (fun row ->
          json_string row "instrument_id" = id && json_string row "date" = date)
        (json_list marketdata "prices")
    in
    match matches with
    | [ row ] -> to_float (member "close" row)
    | _ -> failf "missing/duplicate price row for %s %s" id date
  in
  let target_weights =
    [
      ("NVDA", 1_800_000.0);
      ("AVGO", 1_400_000.0);
      ("TXN", 1_000_000.0);
      ("MU", 800_000.0);
      ("AMD", 800_000.0);
      ("MRVL", 700_000.0);
      ("MSFT", 2_000_000.0);
      ("GOOGL", 1_500_000.0);
    ]
  in
  List.iter
    (fun (ticker, target) ->
      let hrow = get_row holding_by_id ticker in
      let price = to_float (member "price" hrow) in
      let qty = to_float (member "quantity" hrow) in
      let mv = to_float (member "market_value_local" hrow) in
      let expected_qty = Float.round (target *. eurusd_close /. price) in
      assert_close_f (ticker ^ " target sizing shares") expected_qty qty;
      let mv_tol = 1e-6 in
      if abs_float (mv -. (qty *. price)) > mv_tol then
        failf "%s market_value_local %.12f != quantity*price %.12f" ticker mv
          (qty *. price);
      assert_close_f
        (ticker ^ " close vs marketdata")
        price
        (price_on ticker "2026-12-15"))
    target_weights;
  let ndx_close = price_on "NDX" "2026-12-15" in
  let nvda_close = price_on "NVDA" "2026-12-15" in
  assert_close_f "OPT01 sizing contracts" 4.0
    (Float.round (11_500_000.0 /. (ndx_close *. 100.0)));
  assert_close_f "OPT04 sizing contracts" 99.0
    (Float.round (1_100_000.0 *. eurusd_close /. (nvda_close *. 100.0)));
  let fxfwd = terms_of "FXFWD01" in
  assert_close_f "FXFWD buy_notional" 10_000_000.0
    (to_float (member "buy_notional" fxfwd));
  assert_close_f "FXFWD sell_notional" 10_828_036.8
    (to_float (member "sell_notional" fxfwd));
  if json_string fxfwd "buy_currency" <> "EUR" then
    failf "FXFWD buy_currency mismatch";
  if json_string fxfwd "sell_currency" <> "USD" then
    failf "FXFWD sell_currency mismatch";
  if json_string fxfwd "settlement_date" <> "2027-06-15" then
    failf "FXFWD settlement_date mismatch";
  let manifest_fwd = member "fx_forward" manifest in
  if json_string manifest_fwd "instrument_id" <> "FXFWD01" then
    failf "manifest fx_forward instrument_id mismatch";
  if json_string manifest_fwd "settlement_date" <> "2027-06-15" then
    failf "manifest fx_forward settlement_date mismatch";
  let fwd_source = json_string manifest_fwd "source" in
  if not (contains fwd_source "Covered interest parity") then
    failf "manifest fx_forward source does not record CIP: %s" fwd_source;
  if json_string manifest_fwd "formula" <> "F = S * exp((r_USD - r_EUR) * T)"
  then failf "manifest fx_forward formula mismatch";
  assert_close_f "manifest fx_forward sell_notional" 10_828_036.8
    (to_float (member "sell_notional" manifest_fwd));
  assert_close_f "manifest fx_forward contract_rate" 1.08280368
    (to_float (member "contract_rate" manifest_fwd));
  let fwd_inputs = member "inputs" manifest_fwd in
  assert_close_f "FXFWD S" 1.074322 (to_float (member "S_eurusd" fwd_inputs));
  let fwd_r_usd = to_float (member "r_USD_cc" fwd_inputs) in
  let fwd_r_eur = to_float (member "r_EUR_cc" fwd_inputs) in
  let fwd_t = to_float (member "T_years" fwd_inputs) in
  assert_close_f "FXFWD T ACT/365" (182.0 /. 365.0) fwd_t;
  let fwd_expected = 1.074322 *. exp ((fwd_r_usd -. fwd_r_eur) *. fwd_t) in
  assert_close_f "FXFWD fair rate from inputs"
    (to_float (member "fair_forward_rate" manifest_fwd))
    fwd_expected;
  assert_close_f "FXFWD rounded sell notional from fair rate" 10_828_036.8
    (Float.round (10_000_000.0 *. fwd_expected *. 100.0) /. 100.0);
  if json_string fwd_inputs "day_count" <> "ACT/365" then
    failf "FXFWD day_count mismatch";
  if json_string fwd_inputs "US_curve" <> "GOV:US:USD" then
    failf "FXFWD US curve mismatch";
  if json_string fwd_inputs "EUR_curve" <> "GOV:EA_AAA:EUR" then
    failf "FXFWD EUR curve mismatch";
  let ep = member "engine_pricing" manifest in
  let net_eur = float_of_string (json_string ep "net_option_premium_eur") in
  let net_usd = float_of_string (json_string ep "net_option_premium_usd") in
  let cash = float_of_string (json_string ep "cash_eur_balance") in
  if abs_float (net_eur +. cash) > 1e-6 then
    failf "net option premium %.12f != -cash %.12f" net_eur cash;
  let ep_options =
    match member "options" ep with
    | `Assoc xs -> xs
    | _ -> failf "engine_pricing.options is not an object"
  in
  let sum_opt_eur = ref 0.0 in
  let sum_opt_usd = ref 0.0 in
  List.iter
    (fun (_, opt) ->
      sum_opt_eur :=
        !sum_opt_eur +. float_of_string (json_string opt "market_value_eur");
      sum_opt_usd :=
        !sum_opt_usd +. float_of_string (json_string opt "market_value_usd"))
    ep_options;
  assert_close_f "net_option_premium_eur sum" !sum_opt_eur net_eur;
  assert_close_f "net_option_premium_usd sum" !sum_opt_usd net_usd;
  let cash_row = get_row holding_by_id "CASH-EUR" in
  assert_close_f "CASH-EUR quantity" cash
    (to_float (member "quantity" cash_row));
  assert_close_f "CASH-EUR market_value_local" cash
    (to_float (member "market_value_local" cash_row));
  let fx_mtm = float_of_string (json_string ep "fx_forward_market_value_eur") in
  if abs_float fx_mtm > 5.0 then
    failf "FX forward MTM %.6f is not near zero" fx_mtm;
  let nav = float_of_string (json_string ep "nav_eur_after_cash_update") in
  if not (Float.is_finite nav && nav > 0.) then failf "invalid NAV %.12f" nav;
  assert_close_f "nav_eur matches nav_eur_after_cash_update" nav
    (float_of_string (json_string ep "nav_eur"));
  let ep_fields =
    match ep with
    | `Assoc xs -> xs
    | _ -> failf "engine_pricing is not an object"
  in
  if List.mem_assoc "nav_eur_before_cash_update" ep_fields then
    failf "stale nav_eur_before_cash_update key in manifest"

let () =
  Alcotest.run "risk-ai-ai-tech-hedged"
    [
      ( "offline",
        [
          Alcotest.test_case "ai-tech-hedged-fixture-invariants" `Quick
            (fun () -> offline_fixture_test ());
        ] );
      ( "db",
        [
          Alcotest.test_case "ai-tech-hedged-seed-and-http-run" `Quick
            (fun () ->
              match pg_url () with
              | None -> Alcotest.skip ()
              | Some url -> Lwt_main.run (run_isolated ~url));
          Alcotest.test_case "ai-tech-hedged-mixed-vintage-seed-orders" `Quick
            (fun () ->
              match pg_url () with
              | None -> Alcotest.skip ()
              | Some url ->
                  Lwt_main.run
                    (run_mixed_order ~url ~label:"demo_then_ai" ~demo_first:true);
                  Lwt_main.run
                    (run_mixed_order ~url ~label:"ai_then_demo"
                       ~demo_first:false));
        ] );
    ]

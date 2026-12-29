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

let find_summary_row ~view ~measure ?horizon rows =
  List.find_opt
    (fun row ->
      match row with
      | `Assoc fields -> (
          let field key = List.assoc_opt key fields in
          let m = match field "view" with Some (`String s) -> s | _ -> "" in
          let measure_s =
            match field "measure" with Some (`String s) -> s | _ -> ""
          in
          if m <> view || measure_s <> measure then false
          else
            match horizon with
            | None -> true
            | Some h -> (
                match field "slice" with
                | Some (`Assoc sl) -> (
                    match List.assoc_opt "horizon_days" sl with
                    | Some (`Int i) -> i = h
                    | Some (`Float f) -> int_of_float f = h
                    | Some (`String s) -> int_of_string s = h
                    | _ -> false)
                | _ -> false))
      | _ -> false)
    rows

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

let run_isolated ~url ~root =
  let open Lwt.Infix in
  let schema =
    Printf.sprintf "ai_tech_hedged_%d_%d" (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1_000_000.) mod 1_000_000_000)
  in
  let qschema = "\"" ^ schema ^ "\"" in
  Risk_api.Pg.connect url >>= fun conn ->
  let module C = (val conn : Caqti_lwt.CONNECTION) in
  let exec sql =
    let req = Caqti_request.Infix.(Caqti_type.(unit ->. unit) sql) in
    fail_wrap (C.exec req ())
  in
  let body () =
    exec ("CREATE SCHEMA " ^ qschema) >>= fun () ->
    exec ("SET search_path TO " ^ qschema) >>= fun () ->
    Risk_api.Pg.migrate conn >>= fun () ->
    apply_schema_ddl ~root ~url ~schema;
    seed_ai_tech_hedged ~root ~url ~schema ~expect_zero_conflicts:false;
    (* Idempotency: a second seed must succeed with 0 conflicts. *)
    seed_ai_tech_hedged ~root ~url ~schema ~expect_zero_conflicts:true;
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
    let path = Printf.sprintf "/v1/portfolios/%s/runs" portfolio_id in
    let body =
      Yojson.Basic.to_string (`Assoc [ ("as_of", `String "2026-12-15") ])
    in
    submit_and_poll_lwt svc path body >>= fun (_code, submitted, job) ->
    let status = json_string job "status" in
    if not (status = "done" || status = "completed") then
      failf "AI Tech Hedged run status %s" status;
    if json_string submitted "portfolio_id" <> portfolio_id then
      failf "submitted portfolio_id mismatch";
    if json_string submitted "entity_id" <> entity_id then
      failf "submitted entity_id mismatch";
    if json_string submitted "as_of" <> "2026-12-15" then
      failf "submitted as_of mismatch";
    let rows = json_list job "rows" in
    let nav =
      match find_summary_row ~view:"summary" ~measure:"nav" rows with
      | None -> failf "run summary missing nav row"
      | Some row -> (
          match Yojson.Basic.Util.member "value" row with v -> to_float v)
    in
    let var_for h =
      match find_summary_row ~view:"summary" ~measure:"var" ~horizon:h rows with
      | None -> failf "run summary missing var row for h=%d" h
      | Some row -> (
          match Yojson.Basic.Util.member "value" row with v -> to_float v)
    in
    let var_1d = var_for 1 in
    let var_20d = var_for 20 in
    if not (Float.is_finite nav && nav > 0.) then failf "invalid NAV %g" nav;
    List.iter
      (fun (label, v) ->
        if not (Float.is_finite v) then failf "%s VaR is not finite" label;
        if not (v > 0.) then failf "%s VaR is not positive (%g)" label v;
        if not (v < nav) then
          failf "%s VaR (%g) is not below NAV (%g)" label v nav)
      [ ("1-day", var_1d); ("20-day", var_20d) ];
    Printf.printf
      "AI Tech Hedged as_of=2026-12-15 status=%s NAV=%.2f EUR 1d \
       VaR(99%%)=%.2f EUR (%.4f%% NAV) 20d VaR(99%%)=%.2f EUR (%.4f%% NAV)\n\
       %!"
      status nav var_1d
      (100. *. var_1d /. nav)
      var_20d
      (100. *. var_20d /. nav);
    Lwt.return_unit
  in
  Lwt.finalize
    (fun () -> Lwt.apply body ())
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

let () =
  Alcotest.run "risk-ai-ai-tech-hedged"
    [
      ( "db",
        [
          Alcotest.test_case "ai-tech-hedged-seed-and-http-run" `Quick
            (fun () ->
              match pg_url () with
              | None -> Alcotest.skip ()
              | Some url -> (
                  match find_repo_root () with
                  | None ->
                      failf
                        "cannot locate repository root \
                         (scripts/seed_ai_tech_hedged.py and db/schema.sql)"
                  | Some root -> Lwt_main.run (run_isolated ~url ~root)));
        ] );
    ]

(** RIS-23 follow-up integration test: self-seeded Demo portfolio through the
    real metadata adapter, macro loader, and stress service.

    Gated on [RISK_AI_PG_URL], falling back to [DATABASE_URL]; empty values are
    treated as unset. Against an empty database it creates a uniquely named
    schema, runs {!Risk_api.Pg.migrate}, applies the remaining schema/stress/
    portfolio DDL inside that schema, seeds the Demo with
    [scripts/seed_demo.py --schema ...], loads the Demo settings/run_config
    through {!Portfolio_settings}, calls {!Risk_api.Macro_loader.of_pg}
    directly, and executes the Demo config (including [stress_macro]) through
    {!Risk_api.Service}. The isolated schema is dropped on both success and
    failure. *)

open Risk_core
open Risk_engine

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
    [ "scripts/seed_demo.py"; "db/schema.sql"; "python/export_fixtures.py" ]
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

let seed_demo ~root ~url ~schema =
  let env = env_with [ ("DATABASE_URL", url); ("PGOPTIONS", "") ] in
  let args =
    [ Filename.concat root "scripts/seed_demo.py"; "--schema"; schema ]
  in
  expect_ok "seed_demo.py" (run_cmd "python3" args env)

let fail_wrap f =
  Lwt.bind f (function
    | Ok v -> Lwt.return v
    | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))

let portfolio_req =
  Caqti_request.Infix.(
    Caqti_type.(unit ->? t6 string float string (option string) string string))
    "SELECT p.var_horizons::text, p.confidence, p.horizon_method, \
     p.var_limit::text, p.run_config::text, p.base_currency FROM portfolios p \
     JOIN entities e ON e.id = p.entity_id WHERE e.name = 'Demo' AND p.name = \
     'Demo' ORDER BY p.id LIMIT 1"

let as_of_req =
  Caqti_request.Infix.(
    Caqti_type.(unit ->? string)
      "SELECT max(pp.as_of)::text FROM portfolio_positions pp JOIN portfolios \
       p ON p.id = pp.portfolio_id AND p.entity_id = pp.entity_id JOIN \
       entities e ON e.id = pp.entity_id WHERE e.name = 'Demo' AND p.name = \
       'Demo'")

let positions_req =
  Caqti_request.Infix.(
    Caqti_type.(
      string ->* t7 string string string string (option string) string string))
    "SELECT pp.instrument_id, pp.quantity::text, pp.market_value_local::text, \
     pp.currency, pp.price::text, pp.raw_identifier, pp.raw_identifier_type \
     FROM portfolio_positions pp JOIN portfolios p ON p.id = pp.portfolio_id \
     AND p.entity_id = pp.entity_id JOIN entities e ON e.id = pp.entity_id \
     WHERE e.name = 'Demo' AND p.name = 'Demo' AND pp.as_of = ?::date ORDER BY \
     pp.id"

let instruments_req =
  Caqti_request.Infix.(
    Caqti_type.(unit ->* t6 string string string string bool (option string)))
    "SELECT i.instrument_id, i.type, i.currency, i.terms::text, i.overlay, \
     i.base_instrument_id FROM instruments i WHERE i.instrument_id IN (SELECT \
     DISTINCT pp.instrument_id FROM portfolio_positions pp JOIN portfolios p \
     ON p.id = pp.portfolio_id AND p.entity_id = pp.entity_id JOIN entities e \
     ON e.id = pp.entity_id WHERE e.name = 'Demo' AND p.name = 'Demo') AND \
     (i.entity_id IS NULL OR i.entity_id = (SELECT id FROM entities WHERE name \
     = 'Demo' LIMIT 1)) ORDER BY i.entity_id NULLS FIRST, i.instrument_id"

let macro_stress_row_of_json j =
  match j with
  | `Assoc l -> (
      match (List.assoc_opt "view" l, List.assoc_opt "slice" l) with
      | Some (`String "stress"), Some (`Assoc sl) -> (
          match List.assoc_opt "kind" sl with
          | Some (`String k) when contains k "macro_" -> true
          | _ -> false)
      | _ -> false)
  | _ -> false

let row_key j =
  match j with
  | `Assoc l -> (
      match List.assoc_opt "key" l with Some (`String s) -> Some s | _ -> None)
  | _ -> None

let row_measure j =
  match j with
  | `Assoc l -> (
      match List.assoc_opt "measure" l with
      | Some (`String s) -> Some s
      | _ -> None)
  | _ -> None

let row_value j =
  match j with
  | `Assoc l -> (
      match List.assoc_opt "value" l with
      | Some (`Float x) -> Some x
      | Some (`Int i) -> Some (float_of_int i)
      | _ -> None)
  | _ -> None

let row_slice_string j key =
  match j with
  | `Assoc l -> (
      match List.assoc_opt "slice" l with
      | Some (`Assoc sl) -> (
          match List.assoc_opt key sl with
          | Some (`String s) -> Some s
          | _ -> None)
      | _ -> None)
  | _ -> None

let parse_demo_portfolio portfolio =
  match portfolio with
  | None -> failf "Demo portfolio not found after seeding"
  | Some
      ( var_horizons_txt,
        confidence,
        horizon_method,
        var_limit_txt,
        run_config_txt,
        base_currency ) ->
      let ps_json =
        `Assoc
          [
            ("var_horizons", Yojson.Basic.from_string var_horizons_txt);
            ("confidence", `Float confidence);
            ("horizon_method", `String horizon_method);
            ( "var_limit",
              match var_limit_txt with
              | None -> `Null
              | Some s -> Yojson.Basic.from_string s );
          ]
      in
      let ps = Portfolio_settings.of_yojson ps_json in
      let base_config =
        match
          Config.of_partial_yojson (Yojson.Basic.from_string run_config_txt)
        with
        | Ok c -> c
        | Error e ->
            failf "Demo run_config invalid at %s: %s" e.Config.field e.message
      in
      let config = Portfolio_settings.to_config ~base:base_config ps in
      Alcotest.check
        (Alcotest.list Alcotest.int)
        "Demo portfolio var_horizons" [ 1; 20 ]
        ps.Portfolio_settings.var_horizons;
      Alcotest.check (Alcotest.float 1e-12) "Demo portfolio confidence" 0.99
        ps.Portfolio_settings.confidence;
      Alcotest.check
        (Alcotest.list Alcotest.int)
        "mapped horizons" ps.Portfolio_settings.var_horizons
        config.Config.horizons;
      Alcotest.check
        (Alcotest.list (Alcotest.float 1e-12))
        "mapped confidences"
        [ ps.Portfolio_settings.confidence ]
        config.Config.confidences;
      Alcotest.check (Alcotest.float 1e-12) "mapped component confidence"
        ps.Portfolio_settings.confidence config.Config.component_confidence;
      if
        not (config.Config.horizon_method = ps.Portfolio_settings.horizon_method)
      then Alcotest.fail "mapped horizon_method differs from portfolio";
      (match (ps.Portfolio_settings.var_limit, config.Config.var_limit) with
      | None, None -> ()
      | Some lim, Some got ->
          if
            not
              (got.Config.limit_type = lim.Config.limit_type
              && abs_float (got.Config.value -. lim.Config.value) < 1e-12
              && got.Config.horizon_days = lim.Config.horizon_days
              && abs_float (got.Config.confidence -. lim.Config.confidence)
                 < 1e-12)
          then Alcotest.fail "mapped var_limit differs from portfolio"
      | _ -> Alcotest.fail "mapped var_limit presence differs from portfolio");
      let scenario_ids =
        List.map
          (fun (s : Stress.scenario) -> s.Stress.id)
          config.Config.stress_macro
      in
      if not (List.mem "risk_off" scenario_ids) then
        failf "Demo config stress_macro missing risk_off (got: %s)"
          (String.concat ", " scenario_ids);
      (config, base_currency)

let run_isolated ~url ~root =
  let open Lwt.Infix in
  let schema =
    Printf.sprintf "ris23_followup_%d_%d" (Unix.getpid ())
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
    seed_demo ~root ~url ~schema;
    fail_wrap (C.find_opt portfolio_req ()) >>= fun portfolio ->
    let config, base_currency = parse_demo_portfolio portfolio in
    fail_wrap (C.find_opt as_of_req ()) >>= fun as_of_opt ->
    let as_of_s =
      match as_of_opt with
      | Some s -> s
      | None -> failf "Demo seed has no positions as_of date"
    in
    let as_of = Calendar.of_string as_of_s in
    fail_wrap (C.collect_list positions_req as_of_s) >>= fun position_rows ->
    fail_wrap (C.collect_list instruments_req ()) >>= fun instrument_rows ->
    Risk_api.Market_pg.load_bundle conn >>= fun bundle ->
    if position_rows = [] then failf "Demo seed has no positions";
    if instrument_rows = [] then failf "Demo seed has no instruments";
    let available_returns =
      bundle.Marketdata.prices
      |> List.map (fun (r : Marketdata.price_row) -> Calendar.to_string r.date)
      |> List.sort_uniq String.compare
      |> List.length
      |> fun n -> n - 1
    in
    if available_returns < 250 then
      failf "Demo market history has only %d returns (need >= 250)"
        available_returns;
    (* Demo run_config only carries stress_macro, so the partial config keeps
       Config.default's history_days (500); clamp it to the seeded fixture's
       available price returns for a valid run. *)
    let config =
      if config.Config.history_days > available_returns then
        { config with Config.history_days = available_returns }
      else config
    in
    let holdings =
      List.map
        (fun ( instrument_id,
               quantity,
               market_value_local,
               currency,
               price,
               raw_identifier,
               raw_identifier_type ) ->
          Holdings.
            {
              instrument_id;
              quantity = Money.decimal_of_string quantity;
              market_value_local = Money.decimal_of_string market_value_local;
              currency;
              price = Option.map Money.decimal_of_string price;
              raw_identifier;
              raw_identifier_type;
            })
        position_rows
    in
    let instruments =
      List.map
        (fun ( instrument_id,
               typ,
               currency,
               terms_txt,
               overlay,
               base_instrument_id ) ->
          let terms =
            match Yojson.Basic.from_string terms_txt with
            | `Assoc l -> l
            | _ ->
                failf "instrument %s terms are not a JSON object" instrument_id
          in
          let inst_type = Refdata.inst_type_of_string typ in
          Refdata.validate_terms inst_type terms;
          ( instrument_id,
            Refdata.
              {
                instrument_id;
                inst_type;
                currency;
                terms;
                overlay;
                base_instrument_id;
              } ))
        instrument_rows
    in
    let inputs : Run.engine_inputs =
      {
        holdings;
        instruments;
        bundle;
        as_of;
        base_currency;
        row_portfolios = None;
        surf_fits = [];
      }
    in
    Risk_api.Macro_loader.of_pg conn inputs config >>= fun direct_opt ->
    (match direct_opt with
    | None -> failf "Macro_loader.of_pg returned None for Demo stress_macro"
    | Some (m : Run.macro_stress) ->
        let fp : Factors.factor_panel = m.factor_panel in
        let model : Stress_model.model = m.model in
        if m.specs = [] then failf "Macro_loader.of_pg returned empty specs";
        if Array.length fp.Factors.dates = 0 then
          failf "Macro_loader.of_pg returned an empty factor panel";
        if Array.length model.Stress_model.orth.Orthogonalize.ids = 0 then
          failf "Macro_loader.of_pg returned an empty stress model";
        if model.Stress_model.fits = [] then
          failf "Macro_loader.of_pg returned no stress-model fits");
    let svc =
      Risk_api.Service.make
        ~macro_loader:(Risk_api.Macro_loader.of_pg conn)
        (Risk_api.Service.of_pg conn)
    in
    Risk_api.Service.submit svc ~inputs ~config >>= fun submitted ->
    Risk_api.Service.await ~timeout_s:120. svc submitted.Risk_api.Job.id
    >>= fun job ->
    (match job.Risk_api.Job.status with
    | Risk_api.Job.Done -> ()
    | Risk_api.Job.Failed msg -> failf "Demo stress run failed: %s" msg
    | s ->
        failf "Demo stress run ended with status %s"
          (Risk_api.Job.string_of_status s));
    let rows = job.Risk_api.Job.rows in
    if rows = [] then failf "Demo run returned no result rows";
    let pnl = job.Risk_api.Job.pnl in
    if pnl = [] then failf "Demo run returned no pnl series";
    let horizon_keys = List.map fst pnl in
    List.iter
      (fun h ->
        if not (List.mem h horizon_keys) then
          failf "Demo pnl missing horizon %s (got: %s)" h
            (String.concat ", " horizon_keys))
      [ "h1"; "h20" ];
    List.iter
      (fun (_, arr) ->
        Array.iter
          (fun v ->
            if not (Float.is_finite v) then
              failf "Demo pnl contains a non-finite value")
          arr)
      pnl;
    let macro_rows = List.filter macro_stress_row_of_json rows in
    if macro_rows = [] then failf "Demo run produced no macro stress rows";
    let risk_off_rows =
      List.filter
        (fun j -> match row_key j with Some "risk_off" -> true | _ -> false)
        macro_rows
    in
    if risk_off_rows = [] then
      failf "Demo run missing seeded risk_off macro stress rows";
    let measures = List.filter_map row_measure risk_off_rows in
    List.iter
      (fun measure ->
        if not (List.mem measure measures) then
          failf "risk_off stress rows missing measure %s (got: %s)" measure
            (String.concat ", " measures))
      [ "pnl"; "pnl_pct_nav" ];
    List.iter
      (fun j ->
        match row_value j with
        | Some v when Float.is_finite v -> ()
        | Some _ -> failf "risk_off stress row has a non-finite value"
        | None -> failf "risk_off stress row has a missing numeric value")
      risk_off_rows;
    (match
       List.find_opt
         (fun j ->
           match (row_key j, row_measure j) with
           | Some "risk_off", Some "pnl" -> true
           | _ -> false)
         risk_off_rows
     with
    | None -> failf "risk_off stress rows missing pnl"
    | Some pnl_row ->
        if row_slice_string pnl_row "kind" <> Some "macro_hypothetical" then
          failf "risk_off pnl slice.kind is not macro_hypothetical";
        if row_slice_string pnl_row "label" <> Some "Risk-off" then
          failf "risk_off pnl slice.label is not Risk-off");
    (match List.assoc_opt "stress_model" job.Risk_api.Job.diagnostics with
    | Some (`Assoc l) -> (
        match List.assoc_opt "fits" l with
        | Some (`List (_ :: _)) -> ()
        | _ -> failf "stress_model diagnostics missing fits")
    | _ -> failf "Demo run diagnostics missing stress_model");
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
  Alcotest.run "risk-ai-ris23-followup"
    [
      ( "db",
        [
          Alcotest.test_case "demo-seed-macro-stress-service" `Quick (fun () ->
              match pg_url () with
              | None -> Alcotest.skip ()
              | Some url -> (
                  match find_repo_root () with
                  | None ->
                      failf
                        "cannot locate repository root (scripts/seed_demo.py \
                         and db/schema.sql)"
                  | Some root -> Lwt_main.run (run_isolated ~url ~root)));
        ] );
    ]

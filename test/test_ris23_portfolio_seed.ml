(** RIS-23 live-DB check: the seeded market data loads through
    {!Risk_api.Market_pg.load_bundle} and preserves the Gold curve identities
    ([GOV:EA:EUR], [GOV:EA_AAA:EUR]) without legacy SWAP aliases. It also checks
    that the raw synthetic stress-panel series are persisted with non-null
    levels for spec version v2 and that the Demo portfolio's [run_config]
    carries a macro stress scenario.

    Gated on [DATABASE_URL] so the normal unit suite passes without a database.
    Each test creates its own isolated schema, applies the migrations it needs,
    seeds fixture data into that schema, and drops the schema on exit. Run with
    [DATABASE_URL=... dune runtest]. *)

open Risk_core

let failf fmt = Printf.ksprintf (fun s -> raise (Failure s)) fmt

let panel_dir () =
  let rel = "fixtures/stress-synthetic-v1" in
  match Sys.getenv_opt "RISK_AI_FIXTURES" with
  | Some dir ->
      let sib = Filename.concat (Filename.dirname dir) "stress-synthetic-v1" in
      if Sys.file_exists (Filename.concat sib "series_panel.csv") then Some sib
      else if Sys.file_exists (Filename.concat rel "series_panel.csv") then
        Some rel
      else None
  | None ->
      if Sys.file_exists (Filename.concat rel "series_panel.csv") then Some rel
      else None

let abs_path path =
  if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path
  else path

let repo_root () =
  let rec walk dir =
    if Sys.file_exists (Filename.concat dir "db/migrate.sh") then dir
    else
      let parent = Filename.dirname dir in
      if String.equal parent dir then
        failf "cannot locate repository root from %s" (Sys.getcwd ())
      else walk parent
  in
  walk (Sys.getcwd ())

let environment_with overrides =
  let overridden key =
    List.exists (fun (k, _) -> String.equal k key) overrides
  in
  let key_of entry =
    match String.index_opt entry '=' with
    | Some i -> String.sub entry 0 i
    | None -> entry
  in
  let inherited =
    Array.to_list (Unix.environment ())
    |> List.filter (fun entry -> not (overridden (key_of entry)))
  in
  let additions = List.map (fun (key, value) -> key ^ "=" ^ value) overrides in
  Array.of_list (inherited @ additions)

let run_command ?(env = Unix.environment ()) prog args =
  let argv = Array.of_list (prog :: args) in
  let pid =
    Unix.create_process_env prog argv env Unix.stdin Unix.stdout Unix.stderr
  in
  match snd (Unix.waitpid [] pid) with
  | Unix.WEXITED 0 -> ()
  | Unix.WEXITED code ->
      failf "%s %s exited with status %d" prog (String.concat " " args) code
  | Unix.WSIGNALED signal ->
      failf "%s %s killed by signal %d" prog (String.concat " " args) signal
  | Unix.WSTOPPED signal ->
      failf "%s %s stopped by signal %d" prog (String.concat " " args) signal

let rec remove_tree path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR ->
      Array.iter
        (fun name -> remove_tree (Filename.concat path name))
        (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path

let schema_counter = ref 0

let fresh_schema_name prefix =
  incr schema_counter;
  Printf.sprintf "%s_%d_%d_%d" prefix (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1000.) mod 1_000_000_000)
    !schema_counter

let seed_schema ~env ~root ~panel ~schema url =
  let tmp_dir =
    Filename.concat (Filename.get_temp_dir_name ()) ("ris23_" ^ schema)
  in
  Unix.mkdir tmp_dir 0o700;
  Fun.protect
    ~finally:(fun () -> try remove_tree tmp_dir with Unix.Unix_error _ -> ())
    (fun () ->
      let demo_dir = Filename.concat tmp_dir "demo-v1" in
      run_command ~env "python3"
        [
          Filename.concat root "python/export_fixtures.py";
          "--out";
          demo_dir;
          "--seed";
          "42";
          "--curve-profile";
          "gold";
        ];
      let sql_path = Filename.concat tmp_dir "seed.sql" in
      let py =
        String.concat "\n"
          [
            "import importlib.util, sys";
            "from pathlib import Path";
            "spec = importlib.util.spec_from_file_location('seed_demo', \
             sys.argv[1])";
            "mod = importlib.util.module_from_spec(spec)";
            "spec.loader.exec_module(mod)";
            "mod.FIXTURE_DIR = Path(sys.argv[2])";
            "mod.PANEL_DIR = Path(sys.argv[3])";
            "sql, _ = mod.build_seed_sql()";
            "Path(sys.argv[4]).write_text(sql)";
          ]
      in
      run_command ~env "python3"
        [
          "-c";
          py;
          Filename.concat root "scripts/seed_demo.py";
          demo_dir;
          panel;
          sql_path;
        ];
      run_command ~env "psql"
        [ "-X"; "-q"; "-v"; "ON_ERROR_STOP=1"; "-d"; url; "-f"; sql_path ])

let with_isolated_schema prefix (f : Caqti_lwt.connection -> string -> 'a Lwt.t)
    =
  match Sys.getenv_opt "DATABASE_URL" with
  | None | Some "" -> Alcotest.skip ()
  | Some url ->
      let url = String.trim url in
      let root = repo_root () in
      let schema = fresh_schema_name prefix in
      let qschema = "\"" ^ schema ^ "\"" in
      let env =
        environment_with
          [ ("DATABASE_URL", url); ("PGOPTIONS", "-c search_path=" ^ schema) ]
      in
      let setup () =
        let db_dir = Filename.concat root "db" in
        List.iter
          (fun file ->
            run_command ~env "psql"
              [
                "-X";
                "-q";
                "-v";
                "ON_ERROR_STOP=1";
                "-d";
                url;
                "-f";
                Filename.concat db_dir file;
              ])
          [ "schema.sql"; "runs.sql"; "stress.sql"; "portfolios.sql" ];
        let panel =
          match panel_dir () with
          | Some dir -> abs_path dir
          | None ->
              failf "synthetic stress panel missing (run make stress-panel)"
        in
        seed_schema ~env ~root ~panel ~schema url
      in
      let open Lwt.Infix in
      let fail_wrap p =
        Lwt.bind p (function
          | Ok v -> Lwt.return v
          | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))
      in
      Lwt_main.run
        ( Risk_api.Pg.connect url >>= fun conn ->
          let module C = (val conn : Caqti_lwt.CONNECTION) in
          let exec sql =
            let open Caqti_request.Infix in
            let req = Caqti_type.(unit ->. unit) sql in
            fail_wrap (C.exec req ())
          in
          exec ("CREATE SCHEMA " ^ qschema) >>= fun () ->
          Lwt.finalize
            (fun () ->
              try
                setup ();
                exec ("SET search_path TO " ^ qschema) >>= fun () ->
                f conn schema
              with exn -> Lwt.fail exn)
            (fun () ->
              exec "RESET search_path" >>= fun () ->
              exec ("DROP SCHEMA IF EXISTS " ^ qschema ^ " CASCADE")) )

let test_market_pg_load_bundle () =
  let bundle =
    with_isolated_schema "ris23_market" (fun conn _schema ->
        Risk_api.Market_pg.load_bundle conn)
  in
  let prices = bundle.Marketdata.prices in
  let fx = bundle.Marketdata.fx in
  let curves = bundle.Marketdata.curves in
  let vols = bundle.Marketdata.vols in
  let spreads = bundle.Marketdata.spreads in
  let dividends = bundle.Marketdata.dividends in
  if prices = [] then failf "seeded bundle has no prices";
  if fx = [] then failf "seeded bundle has no fx";
  if curves = [] then failf "seeded bundle has no curves";
  if vols = [] then failf "seeded bundle has no vols";
  if spreads = [] then failf "seeded bundle has no spreads";
  if dividends = [] then failf "seeded bundle has no dividends";
  (try Risk_db.Db.check_curve_grid curves
   with Invalid_argument msg -> failf "seeded curve grid check failed: %s" msg);
  let curve_ids =
    List.map (fun (r : Marketdata.curve_row) -> r.curve_id) curves
    |> List.sort_uniq String.compare
  in
  List.iter
    (fun id ->
      if not (List.mem id curve_ids) then
        failf "seeded bundle missing curve %s (present: %s)" id
          (String.concat ", " curve_ids))
    [ "GOV:EA:EUR"; "GOV:EA_AAA:EUR" ];
  List.iter
    (fun id ->
      if List.mem id curve_ids then
        failf "seeded bundle contains forbidden curve alias %s" id)
    [ "SWAP:EUR"; "SWAP:USD"; "SWAP:GBP" ];
  let latest =
    List.fold_left
      (fun acc (r : Marketdata.curve_row) ->
        match acc with
        | None -> Some r.date
        | Some d -> if Calendar.compare r.date d > 0 then Some r.date else acc)
      None curves
  in
  match latest with
  | None -> failf "seeded bundle has no latest curve date"
  | Some d ->
      let on_latest =
        curves
        |> List.filter (fun (r : Marketdata.curve_row) ->
               Calendar.equal r.date d)
        |> List.map (fun (r : Marketdata.curve_row) -> r.curve_id)
        |> List.sort_uniq String.compare
      in
      List.iter
        (fun id ->
          if not (List.mem id on_latest) then
            failf "seeded bundle missing %s on latest curve date %s" id
              (Calendar.to_string d))
        [ "GOV:EA:EUR"; "GOV:EA_AAA:EUR" ]

let test_raw_macro_panel_and_demo_stress_macro () =
  match Sys.getenv_opt "DATABASE_URL" with
  | None | Some "" -> Alcotest.skip ()
  | Some _ -> (
      match panel_dir () with
      | None -> failf "synthetic stress panel missing (run make stress-panel)"
      | Some dir -> (
          let panel = Stress_panel.load_dir dir in
          let expected_counts = Hashtbl.create 64 in
          List.iter
            (fun (r : Stress_panel.row) ->
              let n =
                Hashtbl.find_opt expected_counts r.series_id
                |> Option.value ~default:0
              in
              Hashtbl.replace expected_counts r.series_id (n + 1))
            panel.rows;
          let defs, obs, run_config =
            with_isolated_schema "ris23_panel" (fun conn _schema ->
                let open Lwt.Infix in
                let fail_wrap f =
                  Lwt.bind f (function
                    | Ok v -> Lwt.return v
                    | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))
                in
                let open Caqti_request.Infix in
                let defs_req =
                  Caqti_type.(unit ->* t4 string string string string)
                    "SELECT factor_id, family, spec::text, spec_hash FROM \
                     factor_definition WHERE spec_version = 'v2'"
                in
                let obs_req =
                  Caqti_type.(string ->* t4 string int int int)
                    "SELECT factor_id, count(*)::int, count(level)::int, \
                     count(ret)::int FROM factor_observations WHERE \
                     spec_version = 'v2' AND data_vintage = ? GROUP BY \
                     factor_id"
                in
                let run_config_req =
                  Caqti_type.(unit ->? string)
                    "SELECT run_config::text FROM portfolios p JOIN entities e \
                     ON e.id = p.entity_id WHERE e.name = 'Demo' AND p.name = \
                     'Demo' ORDER BY p.id LIMIT 1"
                in
                let module C = (val conn : Caqti_lwt.CONNECTION) in
                fail_wrap (C.collect_list defs_req ()) >>= fun defs ->
                fail_wrap (C.collect_list obs_req panel.Stress_panel.vintage)
                >>= fun obs ->
                fail_wrap (C.find_opt run_config_req ()) >>= fun run_config ->
                Lwt.return (defs, obs, run_config))
          in
          let expected_spec_hash =
            "md5:" ^ Digest.to_hex (Digest.string "{}")
          in
          let defs_by_id = Hashtbl.create 64 in
          List.iter
            (fun (fid, family, spec, spec_hash) ->
              Hashtbl.replace defs_by_id fid (family, spec, spec_hash))
            defs;
          let obs_by_id = Hashtbl.create 64 in
          List.iter
            (fun (fid, rows_count, level_count, ret_count) ->
              Hashtbl.replace obs_by_id fid (rows_count, level_count, ret_count))
            obs;
          let total_rows = ref 0 in
          List.iter
            (fun (m : Stress_panel.series_meta) ->
              let fid = m.series_id in
              (match Hashtbl.find_opt defs_by_id fid with
              | None -> failf "factor_definition missing raw series %s" fid
              | Some (family, spec, spec_hash) ->
                  if family <> m.family then
                    failf "factor_definition %s family %s <> %s" fid family
                      m.family;
                  if spec <> "{}" then
                    failf "factor_definition %s spec %S <> {}" fid spec;
                  if spec_hash <> expected_spec_hash then
                    failf "factor_definition %s spec_hash %s <> %s" fid
                      spec_hash expected_spec_hash);
              let expected =
                Hashtbl.find_opt expected_counts fid |> Option.value ~default:0
              in
              match Hashtbl.find_opt obs_by_id fid with
              | None -> failf "factor_observations missing raw series %s" fid
              | Some (rows_count, level_count, ret_count) ->
                  if rows_count <> expected then
                    failf "factor_observations %s has %d rows, panel has %d" fid
                      rows_count expected;
                  if level_count <> rows_count then
                    failf "factor_observations %s has %d/%d non-null levels" fid
                      level_count rows_count;
                  if ret_count <> 0 then
                    failf "factor_observations %s has %d non-null ret values"
                      fid ret_count;
                  total_rows := !total_rows + rows_count)
            panel.Stress_panel.meta;
          if !total_rows <> List.length panel.Stress_panel.rows then
            failf "factor_observations raw rows %d <> panel rows %d" !total_rows
              (List.length panel.Stress_panel.rows);
          match run_config with
          | None -> failf "Demo portfolio not found for stress_macro check"
          | Some txt ->
              let open Yojson.Basic.Util in
              let cfg = Yojson.Basic.from_string txt in
              let scenarios =
                match cfg |> member "stress_macro" with
                | `List xs -> xs
                | _ -> failf "Demo run_config missing stress_macro list"
              in
              if scenarios = [] then
                failf "Demo run_config stress_macro is empty";
              List.iter
                (fun sc ->
                  ignore (Risk_engine.Stress.scenario_of_yojson sc);
                  let id = sc |> member "id" |> to_string in
                  if id <> "risk_off" then
                    failf "unexpected Demo stress_macro scenario %s" id)
                scenarios))

let () =
  Alcotest.run "risk-ai-ris23-portfolio-seed"
    [
      ( "db",
        [
          Alcotest.test_case "market-pg-load-bundle" `Quick
            test_market_pg_load_bundle;
          Alcotest.test_case "raw-macro-panel-and-demo-stress-macro" `Quick
            test_raw_macro_panel_and_demo_stress_macro;
        ] );
    ]

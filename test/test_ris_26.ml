(** RIS-26 tests: execute macro stress scenarios in API runs.

    Covers service execution through the reusable macro loader hook, stress-row
    and diagnostics shape, CLI equivalence for the same fixture/panel,
    persistence payload/normalized stress-model extraction, unchanged runs
    without [stress_macro], and loud failures for missing panels, unknown
    factors, and future data relative to [as_of]. *)

open Risk_core
open Risk_engine

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let fixture_dir () =
  match Sys.getenv_opt "RISK_AI_FIXTURES" with
  | Some d when Sys.file_exists (Filename.concat d "manifest.json") -> Some d
  | _ ->
      if Sys.file_exists "fixtures/mini-v1/manifest.json" then
        Some "fixtures/mini-v1"
      else None

let panel_dir_for dir =
  let sib = Filename.concat (Filename.dirname dir) "stress-synthetic-v1" in
  if Sys.file_exists (Filename.concat sib "series_panel.csv") then Some sib
  else
    let rel = "fixtures/stress-synthetic-v1" in
    if Sys.file_exists (Filename.concat rel "series_panel.csv") then Some rel
    else None

let load_fixture dir =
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
  let manifest = Yojson.Basic.from_file (Filename.concat dir "manifest.json") in
  let as_of = manifest |> member "as_of" |> to_string |> Calendar.of_string in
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
  (inputs, config)

let scenario_json =
  `Assoc
    [
      ("id", `String "risk_off");
      ("label", `String "Risk-off");
      ("kind", `String "hypothetical");
      ("horizon_days", `Int 1);
      ( "shocks",
        `List
          [
            `Assoc
              [
                ("factor_id", `String "CRED_IG");
                ("value", `Float 0.0015);
                ("unit", `String "diff");
              ];
          ] );
      ("window", `Null);
    ]

let macro_scenario () = Stress.scenario_of_yojson scenario_json

let macro_config base =
  { base with Config.stress_macro = [ macro_scenario () ] }

let rows_to_factor_rows (panel : Stress_panel.panel) =
  List.map
    (fun (r : Stress_panel.row) ->
      Risk_api.Macro_loader.
        {
          factor_id = r.series_id;
          spec_version = Risk_api.Pg.stress_spec_version;
          data_vintage = panel.vintage;
          date = r.date;
          level = Some r.value;
          ret = None;
        })
    panel.rows

let panel_source_from_rows rows : Risk_api.Macro_loader.panel_source =
 fun ~as_of -> Lwt.return (Risk_api.Macro_loader.panel_of_rows ~as_of rows)

let submit_and_await ?macro_loader inputs config =
  let svc =
    Risk_api.Service.make ?macro_loader
      (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))
  in
  Lwt_main.run
    (let open Lwt.Infix in
     Risk_api.Service.submit svc ~inputs ~config >>= fun job ->
     Risk_api.Service.await ~timeout_s:60. svc job.Risk_api.Job.id)

let stress_rows_of_json rows =
  List.filter
    (fun j ->
      match j with
      | `Assoc l -> (
          match List.assoc_opt "view" l with
          | Some (`String "stress") -> true
          | _ -> false)
      | _ -> false)
    rows

let macro_rows_of_json rows =
  List.filter
    (fun j ->
      match j with
      | `Assoc l -> (
          match List.assoc_opt "view" l with
          | Some (`String "stress") -> (
              match List.assoc_opt "slice" l with
              | Some (`Assoc sl) -> (
                  match List.assoc_opt "kind" sl with
                  | Some (`String k) -> contains k "macro_"
                  | _ -> false)
              | _ -> false)
          | _ -> false)
      | _ -> false)
    rows

let find_json_key key rows =
  List.find
    (fun j ->
      match j with
      | `Assoc l -> (
          match List.assoc_opt "key" l with
          | Some (`String k) -> String.equal k key
          | _ -> false)
      | _ -> false)
    rows

let json_number j key =
  let open Yojson.Basic.Util in
  match j |> member key with
  | `Float x -> x
  | `Int i -> float_of_int i
  | _ -> failwith ("missing number " ^ key)

let json_string j key =
  let open Yojson.Basic.Util in
  j |> member key |> to_string

let test_macro_executes_and_matches_cli () =
  match fixture_dir () with
  | Some dir -> (
      match panel_dir_for dir with
      | None -> Alcotest.skip ()
      | Some panel_dir ->
          let inputs, base_config = load_fixture dir in
          let panel = Stress_panel.load_dir panel_dir in
          let rows = rows_to_factor_rows panel in
          let config = macro_config base_config in
          let svc =
            Risk_api.Service.make
              ~macro_loader:
                (Risk_api.Macro_loader.of_panel_source
                   (panel_source_from_rows rows))
              (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))
          in
          let job =
            Lwt_main.run
              (let open Lwt.Infix in
               Risk_api.Service.submit svc ~inputs ~config >>= fun job ->
               Risk_api.Service.await ~timeout_s:60. svc job.Risk_api.Job.id)
          in
          Alcotest.check Alcotest.string "status" "done"
            (Risk_api.Job.string_of_status job.Risk_api.Job.status);
          let all_stress = stress_rows_of_json job.Risk_api.Job.rows in
          let macro_rows = macro_rows_of_json all_stress in
          Alcotest.check Alcotest.bool "macro rows non-empty" true
            (macro_rows <> []);
          let sc_rows =
            List.filter
              (fun j ->
                match j with
                | `Assoc l -> (
                    match List.assoc_opt "key" l with
                    | Some (`String k) -> String.equal k "risk_off"
                    | _ -> false)
                | _ -> false)
              macro_rows
          in
          Alcotest.check
            (Alcotest.list Alcotest.string)
            "risk_off measures" [ "pnl"; "pnl_pct_nav" ]
            (List.filter_map
               (fun j ->
                 match j with
                 | `Assoc l -> (
                     match List.assoc_opt "measure" l with
                     | Some (`String m) -> Some m
                     | _ -> None)
                 | _ -> None)
               sc_rows);
          let pnl = find_json_key "risk_off" sc_rows in
          Alcotest.check Alcotest.bool "pnl finite" true
            (Float.is_finite (json_number pnl "value"));
          Alcotest.check Alcotest.string "kind" "macro_hypothetical"
            (let open Yojson.Basic.Util in
             pnl |> member "slice" |> member "kind" |> to_string);
          Alcotest.check Alcotest.int "horizon" 1
            (let open Yojson.Basic.Util in
             pnl |> member "slice" |> member "horizon_days" |> to_int);
          Alcotest.check Alcotest.string "label" "Risk-off"
            (let open Yojson.Basic.Util in
             pnl |> member "slice" |> member "label" |> to_string);
          let sm = List.assoc_opt "stress_model" job.Risk_api.Job.diagnostics in
          (match sm with
          | Some (`Assoc _) -> ()
          | _ -> Alcotest.fail "diagnostics.stress_model missing");
          let sm = Option.get sm in
          Alcotest.check Alcotest.bool "window 2 dates" true
            (let open Yojson.Basic.Util in
             List.length (sm |> member "window" |> to_list) = 2);
          Alcotest.check Alcotest.bool "fits non-empty" true
            (let open Yojson.Basic.Util in
             sm |> member "fits" |> to_list <> []);
          Alcotest.check Alcotest.bool "specs carry lag" true
            (let open Yojson.Basic.Util in
             sm |> member "specs" |> to_list
             |> List.for_all (fun s ->
                    match s |> member "lag" with `Int _ -> true | _ -> false));
          (* CLI-equivalent path: fit the same panel and call run_engine directly. *)
          let state = Market.market_state inputs.Run.bundle inputs.Run.as_of in
          let book =
            Pricing.build_book inputs.Run.holdings inputs.Run.instruments state
              inputs.Run.base_currency None
          in
          let fit =
            Macro_fit.fit_from_panel_defaults panel inputs.Run.bundle book
              ~base_currency:inputs.Run.base_currency
          in
          let cli_res =
            Run.run_engine inputs config
              ~macro_stress:(Some (Macro_fit.to_run_macro fit))
              ()
          in
          let cli_macro =
            List.filter
              (fun (r : Run.result_row) ->
                String.equal r.view "stress"
                && List.mem_assoc "kind" r.slice
                &&
                match List.assoc "kind" r.slice with
                | `String k -> contains k "macro_"
                | _ -> false)
              cli_res.Run.rows
          in
          Alcotest.check Alcotest.int "same macro row count"
            (List.length cli_macro) (List.length macro_rows);
          List.iter2
            (fun (r : Run.result_row) (j : Yojson.Basic.t) ->
              let open Yojson.Basic.Util in
              Alcotest.check
                (Alcotest.option Alcotest.string)
                "row key" r.key
                (match j |> member "key" with `String s -> Some s | _ -> None);
              Alcotest.check Alcotest.string "row measure" r.measure
                (json_string j "measure");
              let got = json_number j "value" in
              let tol = Float.max (abs_float r.value *. 1e-12) 1e-9 in
              if abs_float (got -. r.value) > tol then
                Alcotest.failf "service vs CLI row differs: %.17g vs %.17g" got
                  r.value)
            cli_macro macro_rows)
  | None -> Alcotest.skip ()

let test_persistence_payload_and_extraction () =
  match fixture_dir () with
  | Some dir -> (
      match panel_dir_for dir with
      | None -> Alcotest.skip ()
      | Some panel_dir ->
          let inputs, base_config = load_fixture dir in
          let panel = Stress_panel.load_dir panel_dir in
          let rows = rows_to_factor_rows panel in
          let job =
            submit_and_await
              ~macro_loader:
                (Risk_api.Macro_loader.of_panel_source
                   (panel_source_from_rows rows))
              inputs (macro_config base_config)
          in
          Alcotest.check Alcotest.string "status" "done"
            (Risk_api.Job.string_of_status job.Risk_api.Job.status);
          let payload = Risk_api.Job.payload_to_yojson job in
          let round =
            Risk_api.Job.payload_of_yojson
              (Yojson.Basic.from_string (Yojson.Basic.to_string payload))
          in
          Alcotest.check Alcotest.bool "reloaded has macro rows" true
            (macro_rows_of_json round.Risk_api.Job.rows <> []);
          let sm = Risk_api.Pg.stress_model_of_payload payload in
          (match sm with
          | Some (`Assoc l) ->
              Alcotest.check Alcotest.bool "has fits" true
                (List.mem_assoc "fits" l);
              Alcotest.check Alcotest.bool "has specs" true
                (List.mem_assoc "specs" l)
          | _ -> Alcotest.fail "stress_model not extracted from saved payload");
          Alcotest.check Alcotest.string "spec version" "v2"
            Risk_api.Pg.stress_spec_version;
          let spec_json =
            Yojson.Basic.to_string
              (Factors.spec_to_yojson (List.hd Factors.mvp_specs))
          in
          let h = Risk_api.Pg.spec_hash spec_json in
          Alcotest.check Alcotest.bool "md5 prefix" true
            (String.length h = 36 && String.sub h 0 4 = "md5:");
          Alcotest.check Alcotest.string "md5 deterministic" h
            (Risk_api.Pg.spec_hash spec_json))
  | None -> Alcotest.skip ()

let test_without_macro_unchanged () =
  match fixture_dir () with
  | Some dir ->
      let inputs, base_config = load_fixture dir in
      let config = { base_config with Config.stress_macro = [] } in
      let called = ref false in
      let loader inputs config =
        called := true;
        Risk_api.Macro_loader.unavailable inputs config
      in
      let svc =
        Risk_api.Service.make ~macro_loader:loader
          (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))
      in
      let job =
        Lwt_main.run
          (let open Lwt.Infix in
           Risk_api.Service.submit svc ~inputs ~config >>= fun job ->
           Risk_api.Service.await ~timeout_s:60. svc job.Risk_api.Job.id)
      in
      Alcotest.check Alcotest.string "status" "done"
        (Risk_api.Job.string_of_status job.Risk_api.Job.status);
      Alcotest.check Alcotest.bool "macro loader not called" false !called;
      Alcotest.check Alcotest.bool "no stress_model diag" false
        (List.mem_assoc "stress_model" job.Risk_api.Job.diagnostics);
      Alcotest.check Alcotest.bool "no macro rows" true
        (macro_rows_of_json job.Risk_api.Job.rows = []);
      let direct = Run.run_engine inputs config () in
      Alcotest.check Alcotest.string "rows identical to direct run"
        (Yojson.Basic.to_string (`List (List.map Run.as_json direct.Run.rows)))
        (Yojson.Basic.to_string (`List job.Risk_api.Job.rows));
      Alcotest.check Alcotest.string "pnl identical to direct run"
        (Yojson.Basic.to_string
           (`Assoc
              (List.map
                 (fun (h, a) ->
                   (h, `List (List.map (fun x -> `Float x) (Array.to_list a))))
                 direct.Run.pnl)))
        (Yojson.Basic.to_string
           (`Assoc
              (List.map
                 (fun (h, a) ->
                   (h, `List (List.map (fun x -> `Float x) (Array.to_list a))))
                 job.Risk_api.Job.pnl)))
  | None -> Alcotest.skip ()

let test_missing_panel_fails () =
  let as_of = Calendar.of_string "2026-09-22" in
  (try
     ignore (Risk_api.Macro_loader.panel_of_rows ~as_of []);
     Alcotest.fail "empty rows should fail"
   with Risk_api.Macro_loader.Macro_error msg ->
     Alcotest.check Alcotest.bool "names config.stress_macro" true
       (contains msg "config.stress_macro"));
  match fixture_dir () with
  | Some dir -> (
      let inputs, base_config = load_fixture dir in
      let job = submit_and_await inputs (macro_config base_config) in
      match job.Risk_api.Job.status with
      | Risk_api.Job.Failed msg ->
          Alcotest.check Alcotest.bool "names config.stress_macro" true
            (contains msg "config.stress_macro")
      | s ->
          Alcotest.failf "expected failed, got %s"
            (Risk_api.Job.string_of_status s))
  | None -> Alcotest.skip ()

let test_unknown_factor_fails () =
  match fixture_dir () with
  | Some dir -> (
      match panel_dir_for dir with
      | None -> Alcotest.skip ()
      | Some panel_dir -> (
          let inputs, base_config = load_fixture dir in
          let panel = Stress_panel.load_dir panel_dir in
          let bad =
            Stress.
              {
                id = "bad_factor";
                label = "Bad factor";
                kind = Stress.Hypothetical;
                horizon_days = 1;
                shocks =
                  [
                    {
                      Stress.factor_id = "NO_SUCH_FACTOR";
                      value = 0.01;
                      unit = "diff";
                    };
                  ];
                window = None;
              }
          in
          let config = { base_config with Config.stress_macro = [ bad ] } in
          let job =
            submit_and_await
              ~macro_loader:
                (Risk_api.Macro_loader.of_panel_source (fun ~as_of:_ ->
                     Lwt.return panel))
              inputs config
          in
          match job.Risk_api.Job.status with
          | Risk_api.Job.Failed msg ->
              Alcotest.check Alcotest.bool "names config.stress_macro" true
                (contains msg "config.stress_macro");
              Alcotest.check Alcotest.bool "names factor" true
                (contains msg "NO_SUCH_FACTOR")
          | s ->
              Alcotest.failf "expected failed, got %s"
                (Risk_api.Job.string_of_status s)))
  | None -> Alcotest.skip ()

let test_future_data_relative_to_as_of () =
  let d_old = Calendar.of_string "2024-01-02" in
  let d_future = Calendar.of_string "2026-01-02" in
  let row date level =
    Risk_api.Macro_loader.
      {
        factor_id = "SPRD:IG_USD";
        spec_version = "v2";
        data_vintage = "synthetic-v1";
        date;
        level = Some level;
        ret = None;
      }
  in
  (* Only future rows relative to as_of: missing panel. *)
  let early = Calendar.of_string "2023-06-01" in
  (try
     ignore
       (Risk_api.Macro_loader.panel_of_rows ~as_of:early
          [ row d_old 0.01; row d_future 0.02 ]);
     Alcotest.fail "expected missing panel/future data failure"
   with Risk_api.Macro_loader.Macro_error msg ->
     Alcotest.check Alcotest.bool "names config.stress_macro" true
       (contains msg "config.stress_macro"));
  (* Mixed rows: no future observation is leaked into the panel. *)
  let as_of = Calendar.of_string "2024-06-01" in
  let p =
    Risk_api.Macro_loader.panel_of_rows ~as_of
      [ row d_old 0.01; row d_future 0.02 ]
  in
  Alcotest.check Alcotest.bool "only visible rows" true
    (List.for_all
       (fun (r : Stress_panel.row) -> Calendar.compare r.date as_of <= 0)
       p.Stress_panel.rows);
  (* Service scenario whose historical window is in the future fails loudly. *)
  match fixture_dir () with
  | Some dir -> (
      match panel_dir_for dir with
      | None -> Alcotest.skip ()
      | Some panel_dir -> (
          let inputs, base_config = load_fixture dir in
          let panel = Stress_panel.load_dir panel_dir in
          let max_date =
            List.fold_left
              (fun acc (r : Stress_panel.row) ->
                if Calendar.compare r.date acc > 0 then r.date else acc)
              (List.hd panel.Stress_panel.rows).date panel.Stress_panel.rows
          in
          let fut_start = Calendar.add_business_days max_date 5 in
          let fut_end = Calendar.add_business_days max_date 10 in
          let sc =
            Stress.
              {
                id = "future_hist";
                label = "Future history";
                kind = Stress.Historical;
                horizon_days = 1;
                shocks = [];
                window = Some (fut_start, fut_end);
              }
          in
          let config = { base_config with Config.stress_macro = [ sc ] } in
          (* Request as_of in the future so the panel vintage is available, then the
         scenario window itself is still beyond the panel's data. *)
          let inputs =
            { inputs with Run.as_of = Calendar.add_business_days fut_end 5 }
          in
          let job =
            submit_and_await
              ~macro_loader:
                (Risk_api.Macro_loader.of_panel_source (fun ~as_of:_ ->
                     Lwt.return panel))
              inputs config
          in
          match job.Risk_api.Job.status with
          | Risk_api.Job.Failed msg ->
              Alcotest.check Alcotest.bool "names config.stress_macro" true
                (contains msg "config.stress_macro")
          | s ->
              Alcotest.failf "expected failed, got %s"
                (Risk_api.Job.string_of_status s)))
  | None -> Alcotest.skip ()

let () =
  Alcotest.run "risk-ai-ris-26"
    [
      ( "macro-execution",
        [
          Alcotest.test_case "executes-and-matches-cli" `Quick
            test_macro_executes_and_matches_cli;
          Alcotest.test_case "persists-payload-and-stress-model" `Quick
            test_persistence_payload_and_extraction;
        ] );
      ( "compatibility",
        [
          Alcotest.test_case "without-macro-unchanged" `Quick
            test_without_macro_unchanged;
        ] );
      ( "errors",
        [
          Alcotest.test_case "missing-panel" `Quick test_missing_panel_fails;
          Alcotest.test_case "unknown-factor" `Quick test_unknown_factor_fails;
          Alcotest.test_case "future-data" `Quick
            test_future_data_relative_to_as_of;
        ] );
    ]

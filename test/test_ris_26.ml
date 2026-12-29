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
              (* Engine scenario-application errors pass through unchanged. *)
              Alcotest.check Alcotest.bool "no config.stress_macro prefix" false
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
              Alcotest.check Alcotest.bool "no config.stress_macro prefix" false
                (contains msg "config.stress_macro");
              Alcotest.check Alcotest.bool "names historical date" true
                (contains msg "historical date")
          | s ->
              Alcotest.failf "expected failed, got %s"
                (Risk_api.Job.string_of_status s)))
  | None -> Alcotest.skip ()

(* --- RIS-26 review fixes --- *)

let test_index_currency_mapping () =
  let check sid expected =
    let meta = Risk_api.Macro_loader.meta_of_series_id sid in
    Alcotest.check Alcotest.string sid expected meta.Stress_panel.currency
  in
  check "IDX:SXXP" "EUR";
  check "IDX:TOPIX" "JPY";
  check "IDX:FTSE" "GBP";
  check "IDX:HSI" "HKD";
  check "IDX:SPX" "USD";
  check "IDX:DJIA" "USD"

let test_iso_date_vintage_selection () =
  let mk ~vintage ~date ~level : Risk_api.Macro_loader.factor_row =
    {
      factor_id = "IDX:SPX";
      spec_version = "v2";
      data_vintage = vintage;
      date = Calendar.of_string date;
      level = Some level;
      ret = None;
    }
  in
  let rows =
    [
      mk ~vintage:"2024-01-01" ~date:"2023-12-29" ~level:100.;
      mk ~vintage:"2024-01-10" ~date:"2024-01-09" ~level:110.;
      mk ~vintage:"2024-01-20" ~date:"2024-01-12" ~level:120.;
    ]
  in
  let pick as_of =
    let p =
      Risk_api.Macro_loader.panel_of_rows ~as_of:(Calendar.of_string as_of) rows
    in
    let r = List.hd p.Stress_panel.rows in
    (p.Stress_panel.vintage, r.Stress_panel.value)
  in
  let check label as_of expected =
    Alcotest.check
      (Alcotest.pair Alcotest.string (Alcotest.float 1e-12))
      label expected (pick as_of)
  in
  check "latest before as_of" "2024-01-05" ("2024-01-01", 100.);
  check "vintage equal to as_of included" "2024-01-10" ("2024-01-10", 110.);
  (* The later 2024-01-20 vintage has a visible row date (2024-01-12), but its
     vintage label is after as_of and must still be excluded. *)
  check "later vintage excluded" "2024-01-15" ("2024-01-10", 110.);
  check "latest after window" "2024-01-20" ("2024-01-20", 120.);
  check "strictly before next vintage" "2024-01-09" ("2024-01-01", 100.)

let dummy_macro : Run.macro_stress =
  {
    model =
      {
        Stress_model.orth =
          {
            Orthogonalize.ids = [||];
            means = [||];
            sds_x = [||];
            v = [||];
            r = [||];
            z = [||];
          };
        lambda = 1.;
        fits = [];
      };
    factor_panel = { Factors.ids = [||]; dates = [||]; values = [||] };
    specs = [];
    hierarchy_version = "H1";
    data_vintage = "test";
    cv_scheme = "test";
  }

let run_with_macro ~macro_loader ~macro_runner config =
  let as_of = Calendar.of_string "2024-08-22" in
  let inputs = Risk_api.Job.placeholder_inputs as_of "EUR" in
  let svc =
    Risk_api.Service.make ~macro_loader
      (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))
  in
  Lwt_main.run
    (let open Lwt.Infix in
     Risk_api.Service.submit ~macro_runner svc ~inputs ~config >>= fun job ->
     Risk_api.Service.await ~timeout_s:30. svc job.Risk_api.Job.id)

let test_error_prefix_only_for_macro_errors () =
  let config =
    { Config.default with Config.stress_macro = [ macro_scenario () ] }
  in
  let engine_job =
    run_with_macro config
      ~macro_loader:(fun _ _ -> Lwt.return (Some dummy_macro))
      ~macro_runner:(fun _ _ ~macro_stress:_ ~should_cancel:_ ->
        raise (Run.Engine_config_error "unrelated engine boom"))
  in
  (match engine_job.Risk_api.Job.status with
  | Risk_api.Job.Failed msg ->
      Alcotest.check Alcotest.bool "engine error preserved" true
        (contains msg "unrelated engine boom");
      Alcotest.check Alcotest.bool "no config.stress_macro prefix" false
        (contains msg "config.stress_macro")
  | s ->
      Alcotest.failf "expected failed, got %s" (Risk_api.Job.string_of_status s));
  let loader_job =
    run_with_macro config
      ~macro_loader:(fun _ _ -> Lwt.fail (Failure "loader exploded"))
      ~macro_runner:(fun _ _ ~macro_stress:_ ~should_cancel:_ ->
        Alcotest.fail "macro runner should not run when loading fails")
  in
  match loader_job.Risk_api.Job.status with
  | Risk_api.Job.Failed msg ->
      Alcotest.check Alcotest.bool "macro prefix retained" true
        (contains msg "config.stress_macro");
      Alcotest.check Alcotest.bool "loader detail retained" true
        (contains msg "loader exploded")
  | s ->
      Alcotest.failf "expected failed, got %s" (Risk_api.Job.string_of_status s)

(* --- Postgres round-trip (gated on RISK_AI_PG_URL) --- *)

let json_equal (a : Yojson.Basic.t) (b : Yojson.Basic.t) =
  let rec go a b =
    match (a, b) with
    | `Null, `Null -> true
    | `Bool x, `Bool y -> Bool.equal x y
    | `Int x, `Int y -> Int.equal x y
    | `Float x, `Float y -> Float.equal x y
    | `Int x, `Float y -> Float.equal (float_of_int x) y
    | `Float x, `Int y -> Float.equal x (float_of_int y)
    | `String x, `String y -> String.equal x y
    | `List xs, `List ys ->
        List.length xs = List.length ys && List.for_all2 go xs ys
    | `Assoc xs, `Assoc ys ->
        List.length xs = List.length ys
        && List.for_all
             (fun (k, v) ->
               match List.assoc_opt k ys with
               | Some v' -> go v v'
               | None -> false)
             xs
    | _ -> false
  in
  go a b

let test_pg_round_trip () =
  match Sys.getenv_opt "RISK_AI_PG_URL" with
  | None | Some "" -> Alcotest.skip ()
  | Some url -> (
      match fixture_dir () with
      | None -> Alcotest.skip ()
      | Some dir -> (
          match panel_dir_for dir with
          | None -> Alcotest.skip ()
          | Some panel_dir ->
              let inputs, base_config = load_fixture dir in
              let panel = Stress_panel.load_dir panel_dir in
              let config = macro_config base_config in
              let open Lwt.Infix in
              let open Caqti_request.Infix in
              let fail_wrap f =
                Lwt.bind f (function
                  | Ok v -> Lwt.return v
                  | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))
              in
              let exec conn sql =
                let module C = (val conn : Caqti_lwt.CONNECTION) in
                let req = Caqti_type.(unit ->. unit) sql in
                fail_wrap (C.exec req ())
              in
              let run =
                Risk_api.Pg.connect url >>= fun conn ->
                let schema =
                  Printf.sprintf "ris26_test_%d_%d" (Unix.getpid ())
                    (int_of_float (Unix.gettimeofday () *. 1000.)
                    mod 1_000_000_000)
                in
                let qschema = "\"" ^ schema ^ "\"" in
                exec conn "BEGIN" >>= fun () ->
                Lwt.finalize
                  (fun () ->
                    exec conn ("CREATE SCHEMA " ^ qschema) >>= fun () ->
                    exec conn ("SET LOCAL search_path TO " ^ qschema)
                    >>= fun () ->
                    Risk_api.Pg.migrate conn >>= fun () ->
                    exec conn
                      "CREATE TABLE factor_observations (factor_id TEXT NOT \
                       NULL, spec_version TEXT NOT NULL, data_vintage TEXT NOT \
                       NULL, date DATE NOT NULL, level DOUBLE PRECISION, ret \
                       DOUBLE PRECISION, PRIMARY KEY (factor_id, spec_version, \
                       data_vintage, date), FOREIGN KEY (factor_id, \
                       spec_version) REFERENCES factor_definition (factor_id, \
                       spec_version))"
                    >>= fun () ->
                    exec conn
                      "CREATE VIEW v_factor_observations AS SELECT factor_id, \
                       spec_version, data_vintage, date, level, ret FROM \
                       factor_observations"
                    >>= fun () ->
                    let meta_by_id =
                      List.to_seq
                        (List.map
                           (fun (m : Stress_panel.series_meta) ->
                             (m.series_id, m))
                           panel.Stress_panel.meta)
                      |> Hashtbl.of_seq
                    in
                    let series_ids =
                      List.map
                        (fun (m : Stress_panel.series_meta) -> m.series_id)
                        panel.Stress_panel.meta
                      |> List.sort_uniq String.compare
                    in
                    let exec_req conn req p =
                      let module C = (val conn : Caqti_lwt.CONNECTION) in
                      fail_wrap (C.exec req p)
                    in
                    let spec_req =
                      Caqti_type.(
                        t5 string string string string string ->. unit)
                        "INSERT INTO factor_definition (factor_id, \
                         spec_version, family, spec, spec_hash) VALUES (?, ?, \
                         ?, ?::jsonb, ?) ON CONFLICT DO NOTHING"
                    in
                    Lwt_list.iter_s
                      (fun sid ->
                        let family = (Hashtbl.find meta_by_id sid).family in
                        let spec_json = "{}" in
                        exec_req conn spec_req
                          ( sid,
                            Risk_api.Pg.stress_spec_version,
                            family,
                            spec_json,
                            Risk_api.Pg.spec_hash spec_json ))
                      series_ids
                    >>= fun () ->
                    let obs_req =
                      Caqti_type.(string ->. unit)
                        "INSERT INTO factor_observations (factor_id, \
                         spec_version, data_vintage, date, level, ret) SELECT \
                         factor_id, spec_version, data_vintage, d::date, \
                         level, ret FROM jsonb_to_recordset(?::jsonb) AS \
                         x(factor_id text, spec_version text, data_vintage \
                         text, d text, level double precision, ret double \
                         precision)"
                    in
                    let obs_json rows =
                      `List
                        (List.map
                           (fun (r : Stress_panel.row) ->
                             `Assoc
                               [
                                 ("factor_id", `String r.series_id);
                                 ( "spec_version",
                                   `String Risk_api.Pg.stress_spec_version );
                                 ("data_vintage", `String panel.vintage);
                                 ("d", `String (Calendar.to_string r.date));
                                 ("level", `Float r.value);
                                 ("ret", `Null);
                               ])
                           rows)
                      |> Yojson.Basic.to_string
                    in
                    let rec take n acc xs =
                      if n <= 0 then (List.rev acc, xs)
                      else
                        match xs with
                        | [] -> (List.rev acc, [])
                        | x :: rest -> take (n - 1) (x :: acc) rest
                    in
                    let rec seed rows =
                      match rows with
                      | [] -> Lwt.return_unit
                      | _ ->
                          let chunk, rest = take 1000 [] rows in
                          exec_req conn obs_req (obs_json chunk) >>= fun () ->
                          seed rest
                    in
                    seed panel.Stress_panel.rows >>= fun () ->
                    let svc =
                      Risk_api.Service.make
                        ~macro_loader:(Risk_api.Macro_loader.of_pg conn)
                        (Risk_api.Service.of_pg conn)
                    in
                    Risk_api.Service.submit svc ~inputs ~config
                    >>= fun submitted ->
                    Risk_api.Service.await ~timeout_s:120. svc
                      submitted.Risk_api.Job.id
                    >>= fun reloaded ->
                    Alcotest.check Alcotest.string "submitted status" "done"
                      (Risk_api.Job.string_of_status
                         submitted.Risk_api.Job.status);
                    Alcotest.check Alcotest.string "reloaded status" "done"
                      (Risk_api.Job.string_of_status
                         reloaded.Risk_api.Job.status);
                    Alcotest.check Alcotest.bool "macro rows saved" true
                      (macro_rows_of_json submitted.Risk_api.Job.rows <> []);
                    let saved_payload =
                      Risk_api.Job.payload_to_yojson submitted
                    in
                    let reloaded_payload =
                      Risk_api.Job.payload_to_yojson reloaded
                    in
                    Alcotest.check Alcotest.bool
                      "reloaded payload equals saved payload" true
                      (json_equal saved_payload reloaded_payload);
                    (match
                       ( Risk_api.Pg.stress_model_of_payload saved_payload,
                         Risk_api.Pg.stress_model_of_payload reloaded_payload )
                     with
                    | Some saved_sm, Some reloaded_sm ->
                        Alcotest.check Alcotest.bool
                          "reloaded macro stress_model equals saved" true
                          (json_equal saved_sm reloaded_sm)
                    | _ ->
                        Alcotest.fail
                          "stress_model diagnostics missing after reload");
                    let spec_hash_req =
                      Caqti_type.(t2 string string ->? string)
                        "SELECT spec_hash FROM factor_definition WHERE \
                         factor_id = ? AND spec_version = ?"
                    in
                    let find_spec_hash fid =
                      let module C = (val conn : Caqti_lwt.CONNECTION) in
                      fail_wrap
                        (C.find_opt spec_hash_req
                           (fid, Risk_api.Pg.stress_spec_version))
                    in
                    Lwt_list.iter_s
                      (fun (spec : Factors.factor_spec) ->
                        let spec_json =
                          Yojson.Basic.to_string (Factors.spec_to_yojson spec)
                        in
                        let expected = Risk_api.Pg.spec_hash spec_json in
                        find_spec_hash spec.id >>= fun got ->
                        Alcotest.check
                          (Alcotest.option Alcotest.string)
                          ("persisted spec_hash " ^ spec.id)
                          (Some expected) got;
                        Lwt.return_unit)
                      Factors.mvp_specs
                    >>= fun () ->
                    let model_run_req =
                      Caqti_type.(string ->? string)
                        "SELECT run_id FROM factor_model_run WHERE run_id = ?"
                    in
                    let check_model_run =
                      let module C = (val conn : Caqti_lwt.CONNECTION) in
                      fail_wrap
                        (C.find_opt model_run_req submitted.Risk_api.Job.id)
                    in
                    check_model_run >>= fun got ->
                    Alcotest.check
                      (Alcotest.option Alcotest.string)
                      "factor_model_run persisted"
                      (Some submitted.Risk_api.Job.id) got;
                    Lwt.return_unit)
                  (fun () ->
                    Lwt.catch
                      (fun () -> exec conn "ROLLBACK")
                      (fun _ -> Lwt.return_unit))
              in
              Lwt_main.run run))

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
          Alcotest.test_case "error-prefix-only-macro" `Quick
            test_error_prefix_only_for_macro_errors;
        ] );
      ( "loader",
        [
          Alcotest.test_case "index-currency-mapping" `Quick
            test_index_currency_mapping;
          Alcotest.test_case "iso-date-vintage-selection" `Quick
            test_iso_date_vintage_selection;
        ] );
      ("postgres", [ Alcotest.test_case "round-trip" `Quick test_pg_round_trip ]);
    ]

(** Postgres run store (P7d). Implements [Store.STORE] on the [risk_runs] table
    ([db/runs.sql]); results are JSONB documents, so reads never touch the
    engine. Connect with a [DATABASE_URL] like
    [postgresql://user:pass@host:5432/db]. *)

open Lwt.Infix

let migrate_sql =
  "CREATE TABLE IF NOT EXISTS risk_runs (id TEXT PRIMARY KEY, status TEXT NOT \
   NULL, updated DOUBLE PRECISION NOT NULL, payload JSONB NOT NULL, entity_id \
   TEXT, portfolio_id TEXT)"

(* RIS-23: keep pre-existing risk_runs tables consistent with db/runs.sql.
   The composite FK lives in db/portfolios.sql because the portfolios table is
   not created by the API worker startup path; the CHECK and indexes do not
   depend on portfolios and are created here too. *)
let migrate_column_sql =
  [
    "ALTER TABLE risk_runs ADD COLUMN IF NOT EXISTS entity_id TEXT";
    "ALTER TABLE risk_runs ADD COLUMN IF NOT EXISTS portfolio_id TEXT";
    "DO $$ BEGIN IF NOT EXISTS (SELECT 1 FROM pg_constraint WHERE conrelid = \
     'risk_runs'::regclass AND conname = \
     'risk_runs_entity_portfolio_pair_chk') THEN ALTER TABLE risk_runs ADD \
     CONSTRAINT risk_runs_entity_portfolio_pair_chk CHECK ((entity_id IS NULL) \
     = (portfolio_id IS NULL)); END IF; END $$";
  ]

let migrate_index_sql =
  [
    "CREATE INDEX IF NOT EXISTS risk_runs_updated_idx ON risk_runs (updated \
     DESC)";
    "CREATE INDEX IF NOT EXISTS risk_runs_entity_idx ON risk_runs (entity_id)";
    "CREATE INDEX IF NOT EXISTS risk_runs_portfolio_idx ON risk_runs \
     (portfolio_id)";
    "CREATE INDEX IF NOT EXISTS risk_runs_entity_portfolio_updated_idx ON \
     risk_runs (entity_id, portfolio_id, updated DESC)";
  ]

let upsert_sql =
  "INSERT INTO risk_runs (id, status, updated, payload, entity_id, \
   portfolio_id) VALUES (?, ?, ?, ?::jsonb, ?, ?) ON CONFLICT (id) DO UPDATE \
   SET status = EXCLUDED.status, updated = EXCLUDED.updated, payload = \
   EXCLUDED.payload, entity_id = EXCLUDED.entity_id, portfolio_id = \
   EXCLUDED.portfolio_id"

let find_sql = "SELECT payload FROM risk_runs WHERE id = ?"

let list_sql =
  "SELECT id, payload FROM risk_runs ORDER BY updated DESC LIMIT 200"

let fail_wrap f =
  Lwt.bind f (function
    | Ok v -> Lwt.return v
    | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))

type t = Caqti_lwt.connection

(* A single Caqti connection rejects overlapping operations. The worker shares
   one connection between HTTP handlers, run-store writes, portfolio/market
   loading and macro loading, so serialize every connection user on a per-
   connection mutex. *)
let locks : (t * Lwt_mutex.t) list ref = ref []

let lock_of conn =
  match List.find_opt (fun (c, _) -> c == conn) !locks with
  | Some (_, mu) -> mu
  | None ->
      let mu = Lwt_mutex.create () in
      locks := (conn, mu) :: !locks;
      mu

let with_lock conn f = Lwt_mutex.with_lock (lock_of conn) f
let connect url = fail_wrap (Caqti_lwt_unix.connect (Uri.of_string url))

open Caqti_request.Infix

let migrate_req = Caqti_type.(unit ->. unit) migrate_sql

let upsert_req =
  Caqti_type.(
    t6 string string float string (option string) (option string) ->. unit)
    upsert_sql

let find_req = Caqti_type.(string ->? string) find_sql
let list_req = Caqti_type.(unit ->* t2 string string) list_sql

(** Stress registry DDL (subset of [db/stress.sql], plan D7). Kept in sync
    manually; [db/stress.sql] is the canonical text for manual setups. *)
let stress_ddl =
  [
    "CREATE TABLE IF NOT EXISTS factor_definition (factor_id TEXT NOT NULL, \
     spec_version TEXT NOT NULL, family TEXT NOT NULL, spec JSONB NOT NULL, \
     spec_hash TEXT NOT NULL, PRIMARY KEY (factor_id, spec_version))";
    "CREATE TABLE IF NOT EXISTS hierarchy_version (version_id TEXT PRIMARY \
     KEY, factors JSONB NOT NULL CHECK (jsonb_typeof(factors) = 'array'), \
     effective_from DATE NOT NULL, change_log TEXT NOT NULL DEFAULT '')";
    "CREATE TABLE IF NOT EXISTS factor_model_run (run_id TEXT PRIMARY KEY, \
     hierarchy_version TEXT NOT NULL REFERENCES hierarchy_version \
     (version_id), window_start DATE NOT NULL, window_end DATE NOT NULL, \
     data_vintage TEXT NOT NULL, lambda DOUBLE PRECISION NOT NULL, alpha \
     DOUBLE PRECISION, cv_scheme TEXT NOT NULL, r_matrix JSONB NOT NULL, \
     diagnostics JSONB NOT NULL DEFAULT '{}', created_at TIMESTAMPTZ NOT NULL \
     DEFAULT now())";
    "CREATE TABLE IF NOT EXISTS factor_beta (run_id TEXT NOT NULL REFERENCES \
     factor_model_run (run_id), target_kind TEXT NOT NULL, target_id TEXT NOT \
     NULL, factor_id TEXT NOT NULL, spec_version TEXT NOT NULL, beta_orig \
     DOUBLE PRECISION NOT NULL, std_error DOUBLE PRECISION NOT NULL, v_j \
     DOUBLE PRECISION NOT NULL, delta_r2 DOUBLE PRECISION, flag TEXT NOT NULL \
     DEFAULT '', PRIMARY KEY (run_id, target_kind, target_id, factor_id), \
     FOREIGN KEY (factor_id, spec_version) REFERENCES factor_definition \
     (factor_id, spec_version))";
    "CREATE INDEX IF NOT EXISTS factor_beta_target_idx ON factor_beta \
     (target_kind, target_id)";
    "CREATE TABLE IF NOT EXISTS factor_diagnostics (run_id TEXT NOT NULL \
     REFERENCES factor_model_run (run_id), factor_id TEXT NOT NULL, \
     spec_version TEXT NOT NULL, v_j DOUBLE PRECISION NOT NULL, flag TEXT NOT \
     NULL DEFAULT '', details JSONB NOT NULL DEFAULT '{}', PRIMARY KEY \
     (run_id, factor_id), FOREIGN KEY (factor_id, spec_version) REFERENCES \
     factor_definition (factor_id, spec_version))";
  ]

let migrate (conn : t) =
  let module C = (val conn : Caqti_lwt.CONNECTION) in
  fail_wrap (C.exec migrate_req ()) >>= fun () ->
  (* Columns and the pair CHECK must run before the indexes: on an existing
     pre-RIS-23 risk_runs table the entity_id/portfolio_id indexes fail if
     created before the columns exist. *)
  Lwt_list.iter_s
    (fun sql ->
      let req = Caqti_type.(unit ->. unit) sql in
      fail_wrap (C.exec req ()))
    (migrate_column_sql @ migrate_index_sql @ stress_ddl)

(** Extract the [stress_model] diagnostics object from a run payload, if the run
    carried macro stress. Pure; exported for tests. *)
let stress_model_of_payload (j : Yojson.Basic.t) : Yojson.Basic.t option =
  let open Yojson.Basic.Util in
  match j |> member "diagnostics" |> member "stress_model" with
  | `Assoc _ as sm -> Some sm
  | _ -> None

let hierarchy_req =
  Caqti_type.(t4 string string string string ->. unit)
    "INSERT INTO hierarchy_version (version_id, factors, effective_from, \
     change_log) VALUES (?, ?::jsonb, ?::date, ?) ON CONFLICT DO NOTHING"

let spec_req =
  Caqti_type.(t5 string string string string string ->. unit)
    "INSERT INTO factor_definition (factor_id, spec_version, family, spec, \
     spec_hash) VALUES (?, ?, ?, ?::jsonb, ?) ON CONFLICT DO NOTHING"

let model_run_req =
  Caqti_type.(
    t9 string string string string string float string string string ->. unit)
    "INSERT INTO factor_model_run (run_id, hierarchy_version, window_start, \
     window_end, data_vintage, lambda, cv_scheme, r_matrix, diagnostics) \
     VALUES (?, ?, ?::date, ?::date, ?, ?, ?, ?::jsonb, ?::jsonb) ON CONFLICT \
     DO NOTHING"

let beta_req =
  Caqti_type.(
    t10 string string string string string float float float float string
    ->. unit)
    "INSERT INTO factor_beta (run_id, target_kind, target_id, factor_id, \
     spec_version, beta_orig, std_error, v_j, delta_r2, flag) VALUES (?, ?, ?, \
     ?, ?, ?, ?, ?, ?, ?) ON CONFLICT DO NOTHING"

let diag_req =
  Caqti_type.(t5 string string string float string ->. unit)
    "INSERT INTO factor_diagnostics (run_id, factor_id, spec_version, v_j, \
     flag, details) VALUES (?, ?, ?, ?, ?, '{}'::jsonb) ON CONFLICT DO NOTHING"

(* Factor spec version for persisted definitions. Bumped to "v2" for RIS-21b,
   which switched the EQ_*/FX_*_BASKET/CMD_OIL specs to log returns, so stored
   definitions match what the engine runs. Betas and diagnostics carry the same
   version to satisfy their (factor_id, spec_version) foreign keys. RIS-26
   executes macro stress in API runs through this same persistence path and
   keeps the serialized spec shape (including the stable "lag" key), so the
   persisted version stays "v2". Bump it here if the spec shape changes. *)
let stress_spec_version = "v2"
let spec_hash spec_json = "md5:" ^ Digest.to_hex (Digest.string spec_json)

(** Best-effort normalized persistence of one stress model (plan D7): the JSONB
    payload remains the source of truth for reads; these inserts only make
    betas/diagnostics queryable. Malformed diagnostics are ignored (logged to
    stderr) rather than failing the run save. *)
let persist_stress (conn : t) run_id sm =
  let module C = (val conn : Caqti_lwt.CONNECTION) in
  let open Yojson.Basic.Util in
  let exec req p = fail_wrap (C.exec req p) in
  let body =
    try
      let str k = sm |> member k |> to_string in
      let num k =
        match sm |> member k with
        | `Float x -> x
        | `Int i -> float_of_int i
        | _ -> failwith k
      in
      let strs k = sm |> member k |> to_list |> List.map to_string in
      let floats k =
        sm |> member k |> to_list
        |> List.map (function
             | `Float x -> x
             | `Int i -> float_of_int i
             | _ -> failwith "floats")
      in
      let hierarchy = strs "hierarchy" in
      let v_list = floats "v" in
      let window = strs "window" in
      let window_start = try List.nth window 0 with _ -> "1970-01-01" in
      let window_end = try List.nth window 1 with _ -> window_start in
      let flag_of v = if v < 0.10 then "mostly_explained" else "" in
      let specs =
        sm |> member "specs" |> to_list
        |> List.map (fun s ->
               ( s |> member "id" |> to_string,
                 s |> member "family" |> to_string,
                 Yojson.Basic.to_string s ))
      in
      let fits =
        sm |> member "fits" |> to_list
        |> List.map (fun f ->
               let fl k =
                 f |> member k |> to_list
                 |> List.map (function
                      | `Float x -> x
                      | `Int i -> float_of_int i
                      | _ -> failwith "fit-floats")
               in
               ( f |> member "kind" |> to_string,
                 f |> member "id" |> to_string,
                 fl "beta_orig",
                 fl "se_orig",
                 fl "attrib" ))
      in
      let hv = str "hierarchy_version" in
      let sm_json = Yojson.Basic.to_string sm in
      let r_json = Yojson.Basic.to_string (sm |> member "r_matrix") in
      let hier_json = Yojson.Basic.to_string (sm |> member "hierarchy") in
      exec hierarchy_req (hv, hier_json, window_start, "") >>= fun () ->
      Lwt_list.iter_s
        (fun (fid, family, spec_json) ->
          exec spec_req
            (fid, stress_spec_version, family, spec_json, spec_hash spec_json))
        specs
      >>= fun () ->
      exec model_run_req
        ( run_id,
          hv,
          window_start,
          window_end,
          str "data_vintage",
          num "lambda",
          str "cv_scheme",
          r_json,
          sm_json )
      >>= fun () ->
      Lwt_list.iter_s
        (fun (kind, tid, betas, ses, attribs) ->
          Lwt_list.iter_s
            (fun idx ->
              let fid = List.nth hierarchy idx in
              let v = List.nth v_list idx in
              exec beta_req
                ( run_id,
                  kind,
                  tid,
                  fid,
                  stress_spec_version,
                  List.nth betas idx,
                  List.nth ses idx,
                  v,
                  List.nth attribs idx,
                  flag_of v ))
            (List.init (List.length betas) (fun i -> i)))
        fits
      >>= fun () ->
      Lwt_list.iter_s
        (fun idx ->
          let v = List.nth v_list idx in
          exec diag_req
            (run_id, List.nth hierarchy idx, stress_spec_version, v, flag_of v))
        (List.init (List.length hierarchy) (fun i -> i))
    with exn ->
      Printf.eprintf "pg: stress persistence skipped for run %s (%s)\n%!" run_id
        (Printexc.to_string exn);
      Lwt.return ()
  in
  Lwt.catch
    (fun () -> body)
    (fun exn ->
      Printf.eprintf "pg: stress persistence skipped for run %s (%s)\n%!" run_id
        (Printexc.to_string exn);
      Lwt.return ())

let save (conn : t) (j : Job.t) =
  with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      let payload_json = Job.payload_to_yojson j in
      let payload = Yojson.Basic.to_string payload_json in
      let updated = Unix.gettimeofday () in
      fail_wrap
        (C.exec upsert_req
           ( j.Job.id,
             Job.string_of_status j.Job.status,
             updated,
             payload,
             j.Job.entity_id,
             j.Job.portfolio_id ))
      >>= fun () ->
      match stress_model_of_payload payload_json with
      | None -> Lwt.return ()
      | Some sm -> persist_stress conn j.Job.id sm)

let of_payload s = Some (Job.payload_of_yojson (Yojson.Basic.from_string s))

let unreadable_payload id =
  let as_of = Risk_core.Calendar.of_string "1970-01-01" in
  let inputs = Job.placeholder_inputs as_of "EUR" in
  Job.
    {
      id;
      created = 0.;
      finished = None;
      as_of;
      base_currency = "EUR";
      inputs;
      config = Risk_engine.Config.default;
      status = Job.Failed "stored payload unreadable";
      rows = [];
      pnl = [];
      diagnostics = [];
      var_limit = None;
      entity_id = None;
      portfolio_id = None;
      portfolio_settings = None;
      positions_snapshot = [];
      instruments_snapshot = [];
      input_metadata = None;
      input_hash = None;
    }

let of_list_row (id, s) =
  try Job.payload_of_yojson (Yojson.Basic.from_string s)
  with exn ->
    Printf.eprintf "pg: unreadable stored payload for run %s (%s)\n%!" id
      (Printexc.to_string exn);
    unreadable_payload id

let create conn j = save conn j
let update conn j = save conn j

let get (conn : t) id =
  with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.find_opt find_req id)
      |> Lwt.map (fun opt -> Option.bind opt of_payload))

let list (conn : t) =
  with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.collect_list list_req ()) |> Lwt.map (List.map of_list_row))

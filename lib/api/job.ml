(** Run records (P7d). A run is an async [Run.run_engine] execution: the inputs
    and config are held on the live job so the worker is self-contained. Rows
    are stored pre-serialised ([Run.as_json]) so persistence is a plain JSON
    round-trip with no result parser to maintain. *)

open Risk_core
open Risk_engine

type status =
  | Queued
  | Running
  | Done
  | Cancelled
  | Failed of string

let string_of_status = function
  | Queued -> "queued"
  | Running -> "running"
  | Done -> "done"
  | Cancelled -> "cancelled"
  | Failed _ -> "failed"

let status_of_string s err =
  match s with
  | "queued" -> Queued
  | "running" -> Running
  | "done" -> Done
  | "cancelled" -> Cancelled
  | "failed" -> Failed err
  | _ -> invalid_arg ("unknown run status: " ^ s)

type t = {
  id : string;
  created : float;
  mutable finished : float option;
  as_of : Calendar.date;
  base_currency : string;
  inputs : Run.engine_inputs;
  config : Config.run_config;
  mutable status : status;
  mutable rows : Yojson.Basic.t list;
  mutable pnl : (string * float array) list;
  mutable diagnostics : (string * Yojson.Basic.t) list;
  mutable var_limit : Run.var_limit_result option;
  entity_id : string option;
  portfolio_id : string option;
  portfolio_settings : Yojson.Basic.t option;
  positions_snapshot : Yojson.Basic.t list;
  instruments_snapshot : Yojson.Basic.t list;
  input_metadata : Yojson.Basic.t option;
  input_hash : string option;
}

let is_terminal = function
  | Done | Cancelled | Failed _ -> true
  | Queued | Running -> false

let error_of_status = function Failed s -> Some s | _ -> None

let var_limit_field j =
  match j.var_limit with
  | None -> []
  | Some v -> [ ("var_limit", Run.var_limit_result_to_yojson v) ]

let optional_string key = function
  | None -> []
  | Some s -> [ (key, `String s) ]

let optional_json key = function
  | None -> []
  | Some j -> [ (key, j) ]

let snapshot_fields j =
  match (j.positions_snapshot, j.instruments_snapshot) with
  | [], [] -> []
  | positions, instruments ->
      [ ("positions", `List positions); ("instruments", `List instruments) ]

let to_yojson ?(with_rows = true) ?with_snapshots (j : t) =
  let with_snapshots =
    match with_snapshots with
    | Some b -> b
    | None -> with_rows
  in
  `Assoc
    ([
       ("id", `String j.id);
       ("status", `String (string_of_status j.status));
       ("as_of", `String (Calendar.to_string j.as_of));
       ("base_currency", `String j.base_currency);
       ("created", `Float j.created);
       ("finished", match j.finished with None -> `Null | Some f -> `Float f);
       ( "error",
         match error_of_status j.status with None -> `Null | Some s -> `String s
       );
       ("config", Config.to_yojson j.config);
       ("diagnostics", `Assoc j.diagnostics);
       ("pnl_horizons", `List (List.map (fun (h, _) -> `String h) j.pnl));
     ]
    @ var_limit_field j
    @ optional_string "entity_id" j.entity_id
    @ optional_string "portfolio_id" j.portfolio_id
    @ optional_json "portfolio_settings" j.portfolio_settings
    @ (if with_snapshots then snapshot_fields j else [])
    @ optional_json "input_metadata" j.input_metadata
    @ optional_string "input_hash" j.input_hash
    @ if with_rows then [ ("rows", `List j.rows) ] else [])

(** Empty placeholder inputs for jobs reloaded from persistence. Reloaded jobs
    are results-audit records: resuming them is future work. *)
let placeholder_inputs as_of base_currency =
  Run.
    {
      holdings = [];
      instruments = [];
      bundle =
        Marketdata.
          {
            prices = [];
            fx = [];
            curves = [];
            vols = [];
            spreads = [];
            dividends = [];
          };
      as_of;
      base_currency;
      row_portfolios = None;
      surf_fits = [];
    }

(** Parse persisted listing/instrument snapshots into engine inputs. Reloading
    a payload for listing or GET does not parse snapshots; only callers that
    reuse a stored job (for example a rerun) call this, and malformed snapshots
    fail loudly here. *)
let snapshot_inputs (j : t) =
  let base = placeholder_inputs j.as_of j.base_currency in
  let holdings =
    try Holdings.holdings_of_yojson (`List j.positions_snapshot)
    with exn ->
      invalid_arg
        (Printf.sprintf "payload: malformed positions snapshot (%s)"
           (Printexc.to_string exn))
  in
  let instruments =
    try Refdata.instruments_of_yojson (`List j.instruments_snapshot)
    with exn ->
      invalid_arg
        (Printf.sprintf "payload: malformed instruments snapshot (%s)"
           (Printexc.to_string exn))
  in
  { base with Run.holdings; instruments }

(** Full persistence image (config + result). Stored as one JSONB document by
    the Postgres backend; the memory backend keeps the value. *)
let payload_to_yojson (j : t) =
  `Assoc
    ([
       ("id", `String j.id);
       ("created", `Float j.created);
       ("finished", match j.finished with None -> `Null | Some f -> `Float f);
       ("status", `String (string_of_status j.status));
       ( "error",
         match error_of_status j.status with None -> `Null | Some s -> `String s
       );
       ("as_of", `String (Calendar.to_string j.as_of));
       ("base_currency", `String j.base_currency);
       ("config", Config.to_yojson j.config);
       ("diagnostics", `Assoc j.diagnostics);
       ("rows", `List j.rows);
       ( "pnl",
         `Assoc
           (List.map
              (fun (h, a) ->
                (h, `List (List.map (fun x -> `Float x) (Array.to_list a))))
              j.pnl) );
     ]
    @ var_limit_field j
    @ optional_string "entity_id" j.entity_id
    @ optional_string "portfolio_id" j.portfolio_id
    @ optional_json "portfolio_settings" j.portfolio_settings
    @ snapshot_fields j
    @ optional_json "input_metadata" j.input_metadata
    @ optional_string "input_hash" j.input_hash)

let payload_of_yojson (j : Yojson.Basic.t) =
  let open Yojson.Basic.Util in
  let to_number = function
    | `Float x -> x
    | `Int i -> float_of_int i
    | _ -> invalid_arg "payload: expected number"
  in
  let str k = j |> member k |> to_string in
  let status_s = str "status" in
  let err =
    match j |> member "error" with `Null -> "" | s -> to_string s
  in
  let finished =
    match j |> member "finished" with `Null -> None | f -> Some (to_number f)
  in
  let as_of = Calendar.of_string (str "as_of") in
  let base_currency = str "base_currency" in
  let optional_string key =
    match j |> member key with
    | `Null -> None
    | `String s -> Some s
    | _ -> invalid_arg ("payload: expected string for " ^ key)
  in
  let snapshot_list key =
    match j |> member key with
    | `Null -> []
    | `List xs -> xs
    | _ -> [ `String "malformed snapshot" ]
  in
  let optional_json key =
    match j |> member key with
    | `Null -> None
    | `Assoc _ as v -> Some v
    | _ -> invalid_arg ("payload: expected object for " ^ key)
  in
  let positions_snapshot = snapshot_list "positions" in
  let instruments_snapshot = snapshot_list "instruments" in
  {
    id = str "id";
    created = j |> member "created" |> to_number;
    finished;
    as_of;
    base_currency;
    inputs = placeholder_inputs as_of base_currency;
    config = j |> member "config" |> Config.of_yojson;
    status = status_of_string status_s err;
    rows = j |> member "rows" |> to_list;
    pnl =
      j |> member "pnl" |> to_assoc
      |> List.map (fun (h, v) ->
          (h, Array.of_list (v |> to_list |> List.map to_number)));
    diagnostics = j |> member "diagnostics" |> to_assoc;
    var_limit =
      (match j |> member "var_limit" with
      | `Null -> None
      | v -> Some (Run.var_limit_result_of_yojson v));
    entity_id = optional_string "entity_id";
    portfolio_id = optional_string "portfolio_id";
    portfolio_settings = optional_json "portfolio_settings";
    positions_snapshot;
    instruments_snapshot;
    input_metadata = optional_json "input_metadata";
    input_hash = optional_string "input_hash";
  }

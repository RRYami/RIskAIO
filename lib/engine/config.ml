(** Run configuration + stress scenario definitions. Port of
    [RiskStartUp/src/riskplatform/engine/config.py] (ADR-007, decisions-log
    2026-09-24).

    Everything that changes results lives here and serialises canonically
    ([to_yojson]), so a manifest can hash it ([config_hash]).

    Engine-first note: [historical_window.start]/[end_] are
    {!Risk_core.Calendar.date} values (the Python form uses [datetime.date]);
    JSON keeps ISO strings. *)

type shock_kind = Equity | Fx | Rates | Vol
type scope = All | Currency | Sector | Instrument

type shock = {
  kind : shock_kind;
  size : float;
  scope : scope;
  target : string option;
}

type stress_scenario = {
  id : string;
  label : string;
  shocks : shock list;
  horizon_days : int;
}

(** Starter library of 4 scenarios (decisions-log 2026-09-24). *)
let starter_library =
  [
    {
      id = "EQ_DOWN_20";
      label = "Equities −20%";
      shocks = [ { kind = Equity; size = -0.20; scope = All; target = None } ];
      horizon_days = 1;
    };
    {
      id = "RATES_UP_100";
      label = "Rates +100bp parallel";
      shocks = [ { kind = Rates; size = 100.0; scope = All; target = None } ];
      horizon_days = 1;
    };
    {
      id = "EUR_UP_10";
      label = "EUR +10% vs all";
      shocks =
        [ { kind = Fx; size = (1. /. 1.1) -. 1.; scope = All; target = None } ];
      horizon_days = 1;
    };
    {
      id = "RISK_OFF";
      label =
        "Risk-off: equities −15%, rates −50bp, vol +10pts, safe havens +5% vs \
         EUR";
      shocks =
        [
          { kind = Equity; size = -0.15; scope = All; target = None };
          { kind = Rates; size = -50.0; scope = All; target = None };
          { kind = Vol; size = 10.0; scope = All; target = None };
          { kind = Fx; size = 0.05; scope = Currency; target = Some "USD" };
          { kind = Fx; size = 0.05; scope = Currency; target = Some "CHF" };
          { kind = Fx; size = 0.05; scope = Currency; target = Some "JPY" };
        ];
      horizon_days = 1;
    };
  ]

type historical_window = {
  id : string;
  start : Risk_core.Calendar.date;
  end_ : Risk_core.Calendar.date;
  horizon_days : int;
}

type backtest_config = { days : int; confidence : float }
type method_ = Historical | Montecarlo
type weighting = Equal | Brw
type covariance = Ewma | Sample
type distribution = Gaussian | Student_t

(** Implied-vol scenario model (SSVI surface shocks).
    - [Frozen]: per-option [sigma] stays at the as-of ATM value (status quo).
    - [Bootstrap]: historical latent-surface diffs replayed on their own dates
      (exact equity/vol dependence, requires [surf_fits]).
    - [Gaussian]: joint Gaussian over market factors and retained latent PCs,
      Monte Carlo only (requires [surf_fits]). *)
type vol_model = Frozen | Bootstrap | Gaussian

(** Multi-day horizon shock method (RIS-21 / D11).
    - [Sqrt_h]: scale 1-day shocks by √h (legacy default).
    - [Overlapping]: sum h consecutive 1-day historical factor returns into
      overlapping windows (scale 1, repriced at [horizon_days = h]). *)
type horizon_method = Sqrt_h | Overlapping

let horizon_method_to_string = function
  | Sqrt_h -> "sqrt_h"
  | Overlapping -> "overlapping"

let horizon_method_of_string = function
  | "sqrt_h" -> Sqrt_h
  | "overlapping" -> Overlapping
  | s -> invalid_arg ("unknown horizon_method: " ^ s)

(** Portfolio VaR limit (RIS-27; field names follow the RIS-23 portfolio
    settings schema). [value] is the limit amount in base currency for [Amount],
    or a fraction of NAV for [Pct_nav]. *)
type var_limit_type = Amount | Pct_nav

let var_limit_type_to_string = function
  | Amount -> "amount"
  | Pct_nav -> "pct_nav"

let var_limit_type_of_string = function
  | "amount" -> Amount
  | "pct_nav" -> Pct_nav
  | s -> invalid_arg ("unknown var_limit type: " ^ s)

type var_limit = {
  limit_type : var_limit_type;
  value : float;
  horizon_days : int;
  confidence : float;
}

type run_config = {
  method_ : method_;
  confidences : float list;
  horizons : int list;
  horizon_method : horizon_method;
  history_days : int;
  weighting : weighting;
  brw_lambda : float;
  covariance : covariance;
  ewma_lambda : float;
  curve_pcs : int;
  distribution : distribution;
  nu : float;
  n_scenarios : int;
  seed : int;
  component_confidence : float;
  ucits_limit : float;
  var_limit : var_limit option;  (** RIS-27 portfolio VaR limit *)
  stress : stress_scenario list;
  stress_macro : Stress.scenario list;
  historical_windows : historical_window list;
  worst_window_days : int;
  worst_window_horizon_days : int;
  chunk_size : int;
  backtest : backtest_config option;
  vol_model : vol_model;
  vol_pcs : int;
  vol_universe : string list;  (** underlying ids with SSVI surfaces *)
}

let default =
  {
    method_ = Historical;
    confidences = [ 0.95; 0.975; 0.99 ];
    horizons = [ 1; 10; 20 ];
    horizon_method = Sqrt_h;
    history_days = 500;
    weighting = Equal;
    brw_lambda = 0.99;
    covariance = Ewma;
    ewma_lambda = 0.97;
    curve_pcs = 3;
    distribution = Gaussian;
    nu = 5.0;
    n_scenarios = 10_000;
    seed = 0;
    component_confidence = 0.99;
    ucits_limit = 0.20;
    var_limit = None;
    stress = starter_library;
    stress_macro = [];
    historical_windows = [];
    worst_window_days = 20;
    worst_window_horizon_days = 1;
    chunk_size = 2_000;
    backtest = None;
    vol_model = Frozen;
    vol_pcs = 0;
    vol_universe = [];
  }

let kind c = match c.backtest with None -> "risk" | Some _ -> "backtest"

type field_error = { field : string; message : string }
(** Structured validation/config parsing error. [field] is a path relative to
    the config object, e.g. ["confidences[1]"] or ["stress[0].horizon_days"]. *)

(** RIS-27: horizons must be a non-empty list of unique positive integers. *)
let validate_horizons horizons =
  if horizons = [] then invalid_arg "horizons must be a non-empty list";
  if List.exists (fun h -> h < 1) horizons then
    invalid_arg "horizons must be >= 1 day";
  if List.length (List.sort_uniq Int.compare horizons) <> List.length horizons
  then invalid_arg "horizons must be unique positive integers"

let validate_var_limit c =
  match c.var_limit with
  | None -> ()
  | Some l ->
      if not (Float.is_finite l.value && l.value > 0.) then
        invalid_arg "var_limit.value must be > 0";
      if l.horizon_days < 1 then
        invalid_arg "var_limit.horizon_days must be >= 1";
      if not (0.5 < l.confidence && l.confidence < 1.0) then
        invalid_arg "var_limit.confidence must be in (0.5, 1)";
      if not (List.mem l.horizon_days c.horizons) then
        invalid_arg "var_limit.horizon_days must be included in horizons";
      if
        not
          (List.exists
             (fun a -> abs_float (a -. l.confidence) < 1e-12)
             c.confidences)
      then invalid_arg "var_limit.confidence must be included in confidences"

let ( let* ) = Result.bind

let first_invalid p xs =
  let rec go i = function
    | [] -> None
    | x :: rest -> if p x then Some i else go (i + 1) rest
  in
  go 0 xs

let first_duplicate xs =
  let rec go seen i = function
    | [] -> None
    | x :: rest ->
        if List.mem x seen then Some i else go (x :: seen) (i + 1) rest
  in
  go [] 0 xs

(** Field-aware validation shared by {!validate} and {!of_partial_yojson}.
    Returns the first violation with its path relative to the config. *)
let validate_with_fields c =
  let err field message = Error { field; message } in
  let* () =
    match c.backtest with
    | None -> Ok ()
    | Some b ->
        if b.days < 2 then err "backtest.days" "backtest days must be >= 2"
        else if not (0.5 < b.confidence && b.confidence < 1.0) then
          err "backtest.confidence" "backtest confidence must be in (0.5, 1)"
        else Ok ()
  in
  let* () =
    if c.history_days < 250 then
      err "history_days" "history_days must be >= 250 (Q12)"
    else Ok ()
  in
  let* () =
    match c.confidences with
    | [] -> err "confidences" "confidences must be in (0.5, 1)"
    | xs -> (
        match first_invalid (fun x -> not (0.5 < x && x < 1.0)) xs with
        | None -> Ok ()
        | Some i ->
            err
              (Printf.sprintf "confidences[%d]" i)
              "confidences must be in (0.5, 1)")
  in
  let* () =
    match c.horizons with
    | [] -> err "horizons" "horizons must be a non-empty list"
    | xs -> (
        match first_invalid (fun h -> h < 1) xs with
        | None -> (
            match first_duplicate xs with
            | Some _ ->
                err "horizons" "horizons must be unique positive integers"
            | None -> Ok ())
        | Some i ->
            err (Printf.sprintf "horizons[%d]" i) "horizons must be >= 1 day")
  in
  let* () =
    match c.var_limit with
    | None -> Ok ()
    | Some l ->
        if not (Float.is_finite l.value && l.value > 0.) then
          err "var_limit.value" "var_limit.value must be > 0"
        else if l.horizon_days < 1 then
          err "var_limit.horizon_days" "var_limit.horizon_days must be >= 1"
        else if not (0.5 < l.confidence && l.confidence < 1.0) then
          err "var_limit.confidence" "var_limit.confidence must be in (0.5, 1)"
        else if not (List.mem l.horizon_days c.horizons) then
          err "var_limit.horizon_days"
            "var_limit.horizon_days must be included in horizons"
        else if
          not
            (List.exists
               (fun a -> abs_float (a -. l.confidence) < 1e-12)
               c.confidences)
        then
          err "var_limit.confidence"
            "var_limit.confidence must be included in confidences"
        else Ok ()
  in
  let* () =
    if c.curve_pcs < 0 || c.curve_pcs > 12 then
      err "curve_pcs" "curve_pcs must be in 0..12"
    else Ok ()
  in
  let* () =
    match
      first_invalid
        (fun (s : Stress.scenario) -> s.horizon_days < 1)
        c.stress_macro
    with
    | Some i ->
        err
          (Printf.sprintf "stress_macro[%d].horizon_days" i)
          "stress_macro horizon_days must be >= 1"
    | None -> Ok ()
  in
  let* () =
    match
      first_invalid (fun (s : stress_scenario) -> s.horizon_days < 0) c.stress
    with
    | Some i ->
        err
          (Printf.sprintf "stress[%d].horizon_days" i)
          "stress scenario horizon_days must be >= 0"
    | None -> Ok ()
  in
  let* () =
    match
      first_invalid
        (fun (w : historical_window) -> w.horizon_days < 0)
        c.historical_windows
    with
    | Some i ->
        err
          (Printf.sprintf "historical_windows[%d].horizon_days" i)
          "historical window horizon_days must be >= 0"
    | None -> Ok ()
  in
  let* () =
    if c.worst_window_horizon_days < 0 then
      err "worst_window_horizon_days" "worst_window_horizon_days must be >= 0"
    else Ok ()
  in
  let* () =
    match
      first_duplicate
        (List.map (fun (s : Stress.scenario) -> s.id) c.stress_macro)
    with
    | Some i ->
        err
          (Printf.sprintf "stress_macro[%d].id" i)
          "stress_macro scenario ids must be unique"
    | None -> Ok ()
  in
  let* () =
    if c.method_ = Montecarlo && c.n_scenarios < 100 then
      err "n_scenarios" "n_scenarios must be >= 100"
    else Ok ()
  in
  let* () =
    if c.vol_pcs < 0 then err "vol_pcs" "vol_pcs must be >= 0" else Ok ()
  in
  let* () =
    match c.vol_model with
    | Frozen -> Ok ()
    | Bootstrap | Gaussian ->
        if c.vol_universe = [] then
          err "vol_universe" "vol_model needs a non-empty vol_universe"
        else Ok ()
  in
  match c.vol_model with
  | Gaussian ->
      if c.method_ <> Montecarlo then
        err "vol_model" "Gaussian vol_model needs method=montecarlo"
      else Ok ()
  | _ -> Ok ()

let validate c =
  match validate_with_fields c with
  | Ok () -> ()
  | Error e -> invalid_arg e.message

(* --- JSON (mirrors RunConfig.as_json / from_json) --- *)

let shock_kind_to_string = function
  | Equity -> "equity"
  | Fx -> "fx"
  | Rates -> "rates"
  | Vol -> "vol"

let shock_kind_of_string = function
  | "equity" -> Equity
  | "fx" -> Fx
  | "rates" -> Rates
  | "vol" -> Vol
  | s -> invalid_arg ("unknown shock kind: " ^ s)

let scope_to_string = function
  | All -> "all"
  | Currency -> "currency"
  | Sector -> "sector"
  | Instrument -> "instrument"

let scope_of_string = function
  | "all" -> All
  | "currency" -> Currency
  | "sector" -> Sector
  | "instrument" -> Instrument
  | s -> invalid_arg ("unknown scope: " ^ s)

let vol_model_to_string = function
  | Frozen -> "frozen"
  | Bootstrap -> "bootstrap"
  | Gaussian -> "gaussian"

let vol_model_of_string = function
  | "frozen" -> Frozen
  | "bootstrap" -> Bootstrap
  | "gaussian" -> Gaussian
  | s -> invalid_arg ("unknown vol_model: " ^ s)

open Yojson.Basic.Util

let shock_to_yojson s =
  `Assoc
    [
      ("kind", `String (shock_kind_to_string s.kind));
      ("size", `Float s.size);
      ("scope", `String (scope_to_string s.scope));
      ("target", match s.target with None -> `Null | Some t -> `String t);
    ]

let shock_of_yojson j =
  {
    kind = j |> member "kind" |> to_string |> shock_kind_of_string;
    size = j |> member "size" |> to_number;
    scope =
      (match j |> member "scope" with
      | `Null -> All
      | s -> s |> to_string |> scope_of_string);
    target =
      (match j |> member "target" with
      | `Null -> None
      | s -> Some (to_string s));
  }

let scenario_to_yojson (s : stress_scenario) =
  `Assoc
    [
      ("id", `String s.id);
      ("label", `String s.label);
      ("shocks", `List (List.map shock_to_yojson s.shocks));
      ("horizon_days", `Int s.horizon_days);
    ]

let scenario_of_yojson j =
  {
    id = j |> member "id" |> to_string;
    label = j |> member "label" |> to_string;
    shocks = j |> member "shocks" |> to_list |> List.map shock_of_yojson;
    horizon_days =
      (match j |> member "horizon_days" with `Null -> 1 | v -> to_int v);
  }

let window_to_yojson (w : historical_window) =
  `Assoc
    [
      ("id", `String w.id);
      ("start", `String (Risk_core.Calendar.to_string w.start));
      ("end", `String (Risk_core.Calendar.to_string w.end_));
      ("horizon_days", `Int w.horizon_days);
    ]

let window_of_yojson j =
  {
    id = j |> member "id" |> to_string;
    start = j |> member "start" |> to_string |> Risk_core.Calendar.of_string;
    end_ = j |> member "end" |> to_string |> Risk_core.Calendar.of_string;
    horizon_days =
      (match j |> member "horizon_days" with `Null -> 1 | v -> to_int v);
  }

let number_of_json = function
  | `Float x -> x
  | `Int i -> float_of_int i
  | `String s -> float_of_string s
  | _ -> invalid_arg "expected number or decimal string"

let var_limit_to_yojson (l : var_limit) =
  `Assoc
    [
      ("type", `String (var_limit_type_to_string l.limit_type));
      ("value", `Float l.value);
      ("horizon_days", `Int l.horizon_days);
      ("confidence", `Float l.confidence);
    ]

let var_limit_of_yojson j =
  {
    limit_type = j |> member "type" |> to_string |> var_limit_type_of_string;
    value = j |> member "value" |> number_of_json;
    horizon_days = j |> member "horizon_days" |> to_int;
    confidence = j |> member "confidence" |> number_of_json;
  }

let to_yojson c =
  let backtest =
    match c.backtest with
    | None -> []
    | Some b ->
        [
          ( "backtest",
            `Assoc
              [ ("days", `Int b.days); ("confidence", `Float b.confidence) ] );
        ]
  in
  (* RIS-21a: omit the new field while it equals the default so default
     config JSON and its hash stay bit-identical. *)
  let horizon_method =
    match c.horizon_method with
    | Sqrt_h -> []
    | m -> [ ("horizon_method", `String (horizon_method_to_string m)) ]
  in
  (* RIS-27: omit var_limit when absent so default config JSON/hash is stable. *)
  let var_limit =
    match c.var_limit with
    | None -> []
    | Some l -> [ ("var_limit", var_limit_to_yojson l) ]
  in
  `Assoc
    ([
       ( "method",
         `String
           (match c.method_ with
           | Historical -> "historical"
           | Montecarlo -> "montecarlo") );
       ("confidences", `List (List.map (fun x -> `Float x) c.confidences));
       ("horizons", `List (List.map (fun h -> `Int h) c.horizons));
       ("history_days", `Int c.history_days);
       ( "weighting",
         `String (match c.weighting with Equal -> "equal" | Brw -> "brw") );
       ("brw_lambda", `Float c.brw_lambda);
       ( "covariance",
         `String (match c.covariance with Ewma -> "ewma" | Sample -> "sample")
       );
       ("ewma_lambda", `Float c.ewma_lambda);
       ("curve_pcs", `Int c.curve_pcs);
       ( "distribution",
         `String
           (match c.distribution with
           | Gaussian -> "gaussian"
           | Student_t -> "student_t") );
       ("nu", `Float c.nu);
       ("n_scenarios", `Int c.n_scenarios);
       ("seed", `Int c.seed);
       ("component_confidence", `Float c.component_confidence);
       ("ucits_limit", `Float c.ucits_limit);
       ("stress", `List (List.map scenario_to_yojson c.stress));
       ( "stress_macro",
         `List (List.map Stress.scenario_to_yojson c.stress_macro) );
       ( "historical_windows",
         `List (List.map window_to_yojson c.historical_windows) );
       ("worst_window_days", `Int c.worst_window_days);
       ("worst_window_horizon_days", `Int c.worst_window_horizon_days);
       ("chunk_size", `Int c.chunk_size);
       ("vol_model", `String (vol_model_to_string c.vol_model));
       ("vol_pcs", `Int c.vol_pcs);
       ("vol_universe", `List (List.map (fun s -> `String s) c.vol_universe));
     ]
    @ horizon_method @ var_limit @ backtest)

let of_yojson j =
  let method_ =
    match j |> member "method" |> to_string with
    | "historical" -> Historical
    | "montecarlo" -> Montecarlo
    | s -> invalid_arg ("unknown method: " ^ s)
  in
  let weighting =
    match j |> member "weighting" |> to_string with
    | "equal" -> Equal
    | "brw" -> Brw
    | s -> invalid_arg ("unknown weighting: " ^ s)
  in
  let covariance =
    match j |> member "covariance" |> to_string with
    | "ewma" -> Ewma
    | "sample" -> Sample
    | s -> invalid_arg ("unknown covariance: " ^ s)
  in
  let distribution : distribution =
    match j |> member "distribution" |> to_string with
    | "gaussian" -> Gaussian
    | "student_t" -> Student_t
    | s -> invalid_arg ("unknown distribution: " ^ s)
  in
  let backtest =
    match j |> member "backtest" with
    | `Null -> None
    | b ->
        Some
          {
            days = b |> member "days" |> to_int;
            confidence = b |> member "confidence" |> to_number;
          }
  in
  {
    method_;
    confidences = j |> member "confidences" |> to_list |> List.map to_number;
    horizons = j |> member "horizons" |> to_list |> List.map to_int;
    horizon_method =
      (match j |> member "horizon_method" with
      | `Null -> Sqrt_h
      | v -> v |> to_string |> horizon_method_of_string);
    history_days = j |> member "history_days" |> to_int;
    weighting;
    brw_lambda = j |> member "brw_lambda" |> to_number;
    covariance;
    ewma_lambda = j |> member "ewma_lambda" |> to_number;
    curve_pcs = j |> member "curve_pcs" |> to_int;
    distribution;
    nu = j |> member "nu" |> to_number;
    n_scenarios = j |> member "n_scenarios" |> to_int;
    seed = j |> member "seed" |> to_int;
    component_confidence = j |> member "component_confidence" |> to_number;
    ucits_limit = j |> member "ucits_limit" |> to_number;
    var_limit =
      (match j |> member "var_limit" with
      | `Null -> None
      | v -> Some (var_limit_of_yojson v));
    stress = j |> member "stress" |> to_list |> List.map scenario_of_yojson;
    stress_macro =
      (match j |> member "stress_macro" with
      | `Null -> []
      | v -> v |> to_list |> List.map Stress.scenario_of_yojson);
    historical_windows =
      j |> member "historical_windows" |> to_list |> List.map window_of_yojson;
    worst_window_days = j |> member "worst_window_days" |> to_int;
    worst_window_horizon_days =
      (match j |> member "worst_window_horizon_days" with
      | `Null -> 1
      | v -> to_int v);
    chunk_size = j |> member "chunk_size" |> to_int;
    backtest;
    vol_model =
      (match j |> member "vol_model" with
      | `Null -> Frozen
      | s -> s |> to_string |> vol_model_of_string);
    vol_pcs = (match j |> member "vol_pcs" with `Null -> 0 | v -> to_int v);
    vol_universe =
      (match j |> member "vol_universe" with
      | `Null -> []
      | v -> v |> to_list |> List.map to_string);
  }

(* --- Partial config parsing (RIS-24) ---

   HTTP callers may send only the fields they want to change. The supplied
   object is merged over {!default}: missing fields (and explicit [null] on
   top-level config fields) keep the default, supplied values are preserved,
   and arrays replace the default array (so [stress: []] clears the starter
   scenarios). Nested optional fields follow the existing JSON defaults:
   scenario/window [horizon_days] defaults to 1, shock [scope] to all, shock
   [target] and macro-scenario [window] to null. Errors carry a path relative
   to the config object; callers such as the API prefix it with ["config"]. *)

let cfg_error field message = Error { field; message }
let cfg_path parent child = if parent = "" then child else parent ^ "." ^ child
let cfg_index path i = Printf.sprintf "%s[%d]" path i

let cfg_object path = function
  | `Assoc fields -> Ok fields
  | _ -> cfg_error path "expected object"

let cfg_list path = function
  | `List items -> Ok items
  | _ -> cfg_error path "expected array"

let cfg_string path = function
  | `String s -> Ok s
  | _ -> cfg_error path "expected string"

let cfg_number path = function
  | `Int i -> Ok (float_of_int i)
  | `Float f -> Ok f
  | _ -> cfg_error path "expected number"

let cfg_decimal_number path = function
  | `Int i -> Ok (float_of_int i)
  | `Float f -> Ok f
  | `String s -> (
      try Ok (float_of_string s)
      with Failure _ | Invalid_argument _ ->
        cfg_error path "expected number or decimal string")
  | _ -> cfg_error path "expected number or decimal string"

let cfg_int path = function
  | `Int i -> Ok i
  | _ -> cfg_error path "expected integer"

let cfg_get fields key =
  match List.assoc_opt key fields with None -> `Null | Some v -> v

let cfg_check_keys path allowed fields =
  match List.find_opt (fun (k, _) -> not (List.mem k allowed)) fields with
  | None -> Ok ()
  | Some (k, _) ->
      cfg_error (cfg_path path k) (Printf.sprintf "unknown field %S" k)

let cfg_parse_array path parse_item j =
  let* items = cfg_list path j in
  let rec go i acc = function
    | [] -> Ok (List.rev acc)
    | x :: rest ->
        let* v = parse_item (cfg_index path i) x in
        go (i + 1) (v :: acc) rest
  in
  go 0 [] items

let cfg_method path (v : Yojson.Basic.t) : (method_, field_error) result =
  match v with
  | `String "historical" -> Ok Historical
  | `String "montecarlo" -> Ok Montecarlo
  | `String s -> cfg_error path ("unknown method: " ^ s)
  | _ -> cfg_error path "expected string"

let cfg_weighting path (v : Yojson.Basic.t) : (weighting, field_error) result =
  match v with
  | `String "equal" -> Ok Equal
  | `String "brw" -> Ok Brw
  | `String s -> cfg_error path ("unknown weighting: " ^ s)
  | _ -> cfg_error path "expected string"

let cfg_covariance path (v : Yojson.Basic.t) : (covariance, field_error) result
    =
  match v with
  | `String "ewma" -> Ok Ewma
  | `String "sample" -> Ok Sample
  | `String s -> cfg_error path ("unknown covariance: " ^ s)
  | _ -> cfg_error path "expected string"

let cfg_distribution path (v : Yojson.Basic.t) :
    (distribution, field_error) result =
  match v with
  | `String "gaussian" -> Ok Gaussian
  | `String "student_t" -> Ok Student_t
  | `String s -> cfg_error path ("unknown distribution: " ^ s)
  | _ -> cfg_error path "expected string"

let cfg_horizon_method path (v : Yojson.Basic.t) :
    (horizon_method, field_error) result =
  match v with
  | `String "sqrt_h" -> Ok Sqrt_h
  | `String "overlapping" -> Ok Overlapping
  | `String s -> cfg_error path ("unknown horizon_method: " ^ s)
  | _ -> cfg_error path "expected string"

let cfg_vol_model path (v : Yojson.Basic.t) : (vol_model, field_error) result =
  match v with
  | `String "frozen" -> Ok Frozen
  | `String "bootstrap" -> Ok Bootstrap
  | `String "gaussian" -> Ok Gaussian
  | `String s -> cfg_error path ("unknown vol_model: " ^ s)
  | _ -> cfg_error path "expected string"

let cfg_date path = function
  | `String s -> (
      try Ok (Risk_core.Calendar.of_string s)
      with Risk_core.Calendar.Invalid_date m -> cfg_error path m)
  | _ -> cfg_error path "expected date string"

let cfg_shock path j : (shock, field_error) result =
  let* fields = cfg_object path j in
  let* () = cfg_check_keys path [ "kind"; "size"; "scope"; "target" ] fields in
  let* kind =
    match cfg_get fields "kind" with
    | `String "equity" -> Ok Equity
    | `String "fx" -> Ok Fx
    | `String "rates" -> Ok Rates
    | `String "vol" -> Ok Vol
    | `String s -> cfg_error (cfg_path path "kind") ("unknown shock kind: " ^ s)
    | _ -> cfg_error (cfg_path path "kind") "expected string"
  in
  let* size = cfg_number (cfg_path path "size") (cfg_get fields "size") in
  let* scope =
    match cfg_get fields "scope" with
    | `Null -> Ok All
    | `String "all" -> Ok All
    | `String "currency" -> Ok Currency
    | `String "sector" -> Ok Sector
    | `String "instrument" -> Ok Instrument
    | `String s -> cfg_error (cfg_path path "scope") ("unknown scope: " ^ s)
    | _ -> cfg_error (cfg_path path "scope") "expected string"
  in
  let* target =
    match cfg_get fields "target" with
    | `Null -> Ok None
    | `String s -> Ok (Some s)
    | _ -> cfg_error (cfg_path path "target") "expected string or null"
  in
  Ok { kind; size; scope; target }

let cfg_stress_scenario path j : (stress_scenario, field_error) result =
  let* fields = cfg_object path j in
  let* () =
    cfg_check_keys path [ "id"; "label"; "shocks"; "horizon_days" ] fields
  in
  let* id = cfg_string (cfg_path path "id") (cfg_get fields "id") in
  let* label = cfg_string (cfg_path path "label") (cfg_get fields "label") in
  let* shocks =
    cfg_parse_array (cfg_path path "shocks") cfg_shock (cfg_get fields "shocks")
  in
  let* horizon_days =
    match cfg_get fields "horizon_days" with
    | `Null -> Ok 1
    | v -> cfg_int (cfg_path path "horizon_days") v
  in
  Ok { id; label; shocks; horizon_days }

let cfg_window path j : (historical_window, field_error) result =
  let* fields = cfg_object path j in
  let* () =
    cfg_check_keys path [ "id"; "start"; "end"; "horizon_days" ] fields
  in
  let* id = cfg_string (cfg_path path "id") (cfg_get fields "id") in
  let* start = cfg_date (cfg_path path "start") (cfg_get fields "start") in
  let* end_ = cfg_date (cfg_path path "end") (cfg_get fields "end") in
  let* horizon_days =
    match cfg_get fields "horizon_days" with
    | `Null -> Ok 1
    | v -> cfg_int (cfg_path path "horizon_days") v
  in
  Ok { id; start; end_; horizon_days }

let cfg_macro_shock path j =
  let* fields = cfg_object path j in
  let* () = cfg_check_keys path [ "factor_id"; "value"; "unit" ] fields in
  let* factor_id =
    cfg_string (cfg_path path "factor_id") (cfg_get fields "factor_id")
  in
  let* value = cfg_number (cfg_path path "value") (cfg_get fields "value") in
  let* unit = cfg_string (cfg_path path "unit") (cfg_get fields "unit") in
  Ok { Stress.factor_id; value; unit }

let cfg_macro_scenario path j : (Stress.scenario, field_error) result =
  let* fields = cfg_object path j in
  let* () =
    cfg_check_keys path
      [ "id"; "label"; "kind"; "horizon_days"; "shocks"; "window" ]
      fields
  in
  let* id = cfg_string (cfg_path path "id") (cfg_get fields "id") in
  let* label = cfg_string (cfg_path path "label") (cfg_get fields "label") in
  let* kind =
    match cfg_get fields "kind" with
    | `String "hypothetical" -> Ok Stress.Hypothetical
    | `String "historical" -> Ok Stress.Historical
    | `String s ->
        cfg_error (cfg_path path "kind") ("stress: unknown scenario kind " ^ s)
    | _ -> cfg_error (cfg_path path "kind") "expected string"
  in
  let* horizon_days =
    match cfg_get fields "horizon_days" with
    | `Null -> Ok 1
    | v -> cfg_int (cfg_path path "horizon_days") v
  in
  let* shocks =
    cfg_parse_array (cfg_path path "shocks") cfg_macro_shock
      (cfg_get fields "shocks")
  in
  let* window =
    match cfg_get fields "window" with
    | `Null -> Ok None
    | `List [ a; b ] ->
        let* a = cfg_date (cfg_index (cfg_path path "window") 0) a in
        let* b = cfg_date (cfg_index (cfg_path path "window") 1) b in
        Ok (Some (a, b))
    | `List _ ->
        cfg_error (cfg_path path "window") "expected [start, end] date strings"
    | _ -> cfg_error (cfg_path path "window") "expected array or null"
  in
  Ok { Stress.id; label; kind; horizon_days; shocks; window }

let cfg_backtest path j : (backtest_config, field_error) result =
  let* fields = cfg_object path j in
  let* () = cfg_check_keys path [ "days"; "confidence" ] fields in
  let* days = cfg_int (cfg_path path "days") (cfg_get fields "days") in
  let* confidence =
    cfg_number (cfg_path path "confidence") (cfg_get fields "confidence")
  in
  Ok { days; confidence }

let cfg_var_limit path j : (var_limit, field_error) result =
  let* fields = cfg_object path j in
  let* () =
    cfg_check_keys path [ "type"; "value"; "horizon_days"; "confidence" ] fields
  in
  let* limit_type =
    match cfg_get fields "type" with
    | `String "amount" -> Ok Amount
    | `String "pct_nav" -> Ok Pct_nav
    | `String s ->
        cfg_error (cfg_path path "type") ("unknown var_limit type: " ^ s)
    | _ -> cfg_error (cfg_path path "type") "expected string"
  in
  let* value =
    cfg_decimal_number (cfg_path path "value") (cfg_get fields "value")
  in
  let* horizon_days =
    cfg_int (cfg_path path "horizon_days") (cfg_get fields "horizon_days")
  in
  let* confidence =
    cfg_decimal_number
      (cfg_path path "confidence")
      (cfg_get fields "confidence")
  in
  Ok { limit_type; value; horizon_days; confidence }

let cfg_config_keys =
  [
    "method";
    "confidences";
    "horizons";
    "horizon_method";
    "history_days";
    "weighting";
    "brw_lambda";
    "covariance";
    "ewma_lambda";
    "curve_pcs";
    "distribution";
    "nu";
    "n_scenarios";
    "seed";
    "component_confidence";
    "ucits_limit";
    "var_limit";
    "stress";
    "stress_macro";
    "historical_windows";
    "worst_window_days";
    "worst_window_horizon_days";
    "chunk_size";
    "backtest";
    "vol_model";
    "vol_pcs";
    "vol_universe";
  ]

let parse_run_config ?(base = default) j =
  match j with
  | `Null -> Ok base
  | `Assoc fields ->
      (* Missing keys inherit [base]; explicit [null] still resets to the
         module default, preserving RIS-24 partial-config semantics when a
         portfolio layer supplies a non-default base. *)
      let base_fields =
        match to_yojson base with `Assoc fs -> fs | _ -> []
      in
      let fields =
        fields
        @ List.filter
            (fun (k, _) -> not (List.mem_assoc k fields))
            base_fields
      in
      let* () = cfg_check_keys "" cfg_config_keys fields in
      let parse_or key parse default =
        match cfg_get fields key with
        | `Null -> Ok default
        | v -> parse (cfg_path "" key) v
      in
      let* method_ = parse_or "method" cfg_method default.method_ in
      let* confidences =
        parse_or "confidences"
          (fun p v -> cfg_parse_array p (fun ip x -> cfg_number ip x) v)
          default.confidences
      in
      let* horizons =
        parse_or "horizons"
          (fun p v -> cfg_parse_array p (fun ip x -> cfg_int ip x) v)
          default.horizons
      in
      let* horizon_method =
        parse_or "horizon_method" cfg_horizon_method default.horizon_method
      in
      let* history_days =
        parse_or "history_days" cfg_int default.history_days
      in
      let* weighting = parse_or "weighting" cfg_weighting default.weighting in
      let* brw_lambda = parse_or "brw_lambda" cfg_number default.brw_lambda in
      let* covariance =
        parse_or "covariance" cfg_covariance default.covariance
      in
      let* ewma_lambda =
        parse_or "ewma_lambda" cfg_number default.ewma_lambda
      in
      let* curve_pcs = parse_or "curve_pcs" cfg_int default.curve_pcs in
      let* distribution =
        parse_or "distribution" cfg_distribution default.distribution
      in
      let* nu = parse_or "nu" cfg_number default.nu in
      let* n_scenarios = parse_or "n_scenarios" cfg_int default.n_scenarios in
      let* seed = parse_or "seed" cfg_int default.seed in
      let* component_confidence =
        parse_or "component_confidence" cfg_number default.component_confidence
      in
      let* ucits_limit =
        parse_or "ucits_limit" cfg_number default.ucits_limit
      in
      let* var_limit =
        match cfg_get fields "var_limit" with
        | `Null -> Ok default.var_limit
        | v ->
            let* l = cfg_var_limit "var_limit" v in
            Ok (Some l)
      in
      let* stress =
        parse_or "stress"
          (fun p v -> cfg_parse_array p cfg_stress_scenario v)
          default.stress
      in
      let* stress_macro =
        parse_or "stress_macro"
          (fun p v -> cfg_parse_array p cfg_macro_scenario v)
          default.stress_macro
      in
      let* historical_windows =
        parse_or "historical_windows"
          (fun p v -> cfg_parse_array p cfg_window v)
          default.historical_windows
      in
      let* worst_window_days =
        parse_or "worst_window_days" cfg_int default.worst_window_days
      in
      let* worst_window_horizon_days =
        parse_or "worst_window_horizon_days" cfg_int
          default.worst_window_horizon_days
      in
      let* chunk_size = parse_or "chunk_size" cfg_int default.chunk_size in
      let* backtest =
        match cfg_get fields "backtest" with
        | `Null -> Ok default.backtest
        | v ->
            let* b = cfg_backtest "backtest" v in
            Ok (Some b)
      in
      let* vol_model = parse_or "vol_model" cfg_vol_model default.vol_model in
      let* vol_pcs = parse_or "vol_pcs" cfg_int default.vol_pcs in
      let* vol_universe =
        parse_or "vol_universe"
          (fun p v -> cfg_parse_array p (fun ip x -> cfg_string ip x) v)
          default.vol_universe
      in
      Ok
        {
          method_;
          confidences;
          horizons;
          horizon_method;
          history_days;
          weighting;
          brw_lambda;
          covariance;
          ewma_lambda;
          curve_pcs;
          distribution;
          nu;
          n_scenarios;
          seed;
          component_confidence;
          ucits_limit;
          var_limit;
          stress;
          stress_macro;
          historical_windows;
          worst_window_days;
          worst_window_horizon_days;
          chunk_size;
          backtest;
          vol_model;
          vol_pcs;
          vol_universe;
        }
  | _ -> cfg_error "" "expected object"

(** Parse a partial config JSON object without validating it. Missing fields
    (and explicit [null] on top-level fields) take their value from [base].
    [Error e] carries a path relative to the config object. *)
let parse_partial_yojson ?(base = default) j = parse_run_config ~base j

(** Merge a partial config JSON object over [base] (default {!default}) and
    validate it. [Error e] carries a path relative to the config object.
    Reusable by any endpoint or portfolio settings that accept a run
    configuration. *)
let of_partial_yojson ?(base = default) j =
  let* config = parse_run_config ~base j in
  let* () = validate_with_fields config in
  Ok config

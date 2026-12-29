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

let validate_backtest b =
  if b.days < 2 then invalid_arg "backtest days must be >= 2";
  if not (0.5 < b.confidence && b.confidence < 1.0) then
    invalid_arg "backtest confidence must be in (0.5, 1)"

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

let validate c =
  (match c.backtest with None -> () | Some b -> validate_backtest b);
  if c.history_days < 250 then invalid_arg "history_days must be >= 250 (Q12)";
  if
    c.confidences = []
    || List.exists (fun x -> not (0.5 < x && x < 1.0)) c.confidences
  then invalid_arg "confidences must be in (0.5, 1)";
  validate_horizons c.horizons;
  validate_var_limit c;
  if c.curve_pcs < 0 || c.curve_pcs > 12 then
    invalid_arg "curve_pcs must be in 0..12";
  if
    List.exists (fun (s : Stress.scenario) -> s.horizon_days < 1) c.stress_macro
  then invalid_arg "stress_macro horizon_days must be >= 1";
  if
    List.exists (fun (s : stress_scenario) -> s.horizon_days < 0) c.stress
  then invalid_arg "stress scenario horizon_days must be >= 0";
  if
    List.exists
      (fun (w : historical_window) -> w.horizon_days < 0)
      c.historical_windows
  then invalid_arg "historical window horizon_days must be >= 0";
  if c.worst_window_horizon_days < 0 then
    invalid_arg "worst_window_horizon_days must be >= 0";
  if
    List.length
      (List.sort_uniq String.compare
         (List.map (fun (s : Stress.scenario) -> s.id) c.stress_macro))
    <> List.length c.stress_macro
  then invalid_arg "stress_macro scenario ids must be unique";
  if c.method_ = Montecarlo && c.n_scenarios < 100 then
    invalid_arg "n_scenarios must be >= 100";
  if c.vol_pcs < 0 then invalid_arg "vol_pcs must be >= 0";
  (match c.vol_model with
  | Frozen -> ()
  | Bootstrap | Gaussian ->
      if c.vol_universe = [] then
        invalid_arg "vol_model needs a non-empty vol_universe");
  match c.vol_model with
  | Gaussian ->
      if c.method_ <> Montecarlo then
        invalid_arg "Gaussian vol_model needs method=montecarlo"
  | _ -> ()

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

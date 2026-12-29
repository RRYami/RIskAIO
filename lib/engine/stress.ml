(** Macro stress scenarios: generation + translation to engine shocks (agreed
    plan P4; kinds S1/S2, S3 reverse deferred).

    S1 (hypothetical): the user specifies shocks for a subset of macro factors
    in original units (the scenario's primaries). Completion walks the frozen
    hierarchy: in scaled-Z coordinates a specified factor takes exactly its
    specified value net of higher layers, unspecified factors get
    conditional-mean completion ([dz = 0] residuals), and the full shock vector
    is [dx = dz * R]. Specified factors therefore reproduce their input exactly;
    everything downstream of a primary moves by its hierarchy regression.
    Adverse/draw residual variants are deferred.

    S2 (historical): [dx] is the sum of daily factor changes over a named window
    of the factor panel (linear aggregation, consistent with the beta model),
    then translated identically.

    Translation (D4/D8 conventions, two legs for corporate credit, no
    double-counting): instrument targets become [EQ:] log shocks, FX targets
    [FX:] shocks, SWAP/GOV curve-tenor targets [IR:] zero-rate shifts,
    credit-curve targets the pricing [spread_shift], portfolio targets only the
    linear beta P&L cross-check. For a corporate credit curve C whose benchmark
    is B ([credit_rates] links), the macro target set carries the benchmark's
    tenor fits: [IR:C:<tenor>] receives Δz_benchmark while the [Credit_curve]
    residual Δ(z_credit − z_benchmark) stays in [spread_shift] — the rates leg
    is Δz_benchmark, the spread leg the residual, so the repriced curve moves by
    Δz_credit with no double counting. A benchmark tenor fit is only also
    emitted as [IR:B:<tenor>] when B is in the book's curves ([book_curves]);
    otherwise it exists only to feed corporates and would be an unknown engine
    factor. Stray curve-tenor targets on credit curves are averaged per curve
    into [spread_shift] (not summed) and their counts are returned in
    [credit_tenor_counts] for diagnostics. Vol: [VOL_EQ_VIX] points in [dx]
    map to a uniform per-underlying sigma shift (points/100) at the call site. *)

exception Stress_error of string

let err fmt = Printf.ksprintf (fun s -> raise (Stress_error s)) fmt

open Risk_core

type scenario_kind = Hypothetical | Historical

let kind_to_string = function
  | Hypothetical -> "hypothetical"
  | Historical -> "historical"

type macro_shock = {
  factor_id : string;
  value : float;  (** original factor units: decimal return/diff, vol pts *)
  unit : string;
}

type shock_unit = Native | Basis_points | Percent | Vol_points
type factor_family = Return_factor | Diff_factor | Vol_factor

(** Extensible shock-unit registry: accepted unit aliases -> canonical unit. *)
let unit_registry =
  [
    ( [ "decimal"; "log_return"; "simple_return"; "diff"; "factor_units" ],
      Native );
    ([ "bp_diff"; "bp" ], Basis_points);
    ([ "pct"; "pct_change" ], Percent);
    ([ "vol_pts"; "points" ], Vol_points);
  ]

let accepted_units =
  List.concat_map (fun (aliases, _) -> aliases) unit_registry

let shock_unit_of_string unit =
  match
    List.find_opt
      (fun (aliases, _) -> List.exists (String.equal unit) aliases)
      unit_registry
  with
  | Some (_, u) -> u
  | None ->
      err "stress: unknown shock unit %S (accepted units: %s)" unit
        (String.concat ", " accepted_units)

let string_of_factor_family = function
  | Return_factor -> "return"
  | Diff_factor -> "diff"
  | Vol_factor -> "vol"

let factor_family_of_spec (spec : Factors.factor_spec) =
  if String.equal spec.family "vol" then Vol_factor
  else if
    spec.ret_type = Factors.Diff
    || String.equal spec.family "rates"
    || String.equal spec.family "credit"
  then Diff_factor
  else Return_factor

let has_prefix prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

let factor_family_of_id id =
  if has_prefix "VOL_" id then Some Vol_factor
  else if has_prefix "RATE_" id || has_prefix "CRED_" id then Some Diff_factor
  else if
    has_prefix "EQ_" id || has_prefix "FX_" id || has_prefix "CMD_" id
  then Some Return_factor
  else None

let find_spec specs factor_id =
  let find specs =
    List.find_opt
      (fun (spec : Factors.factor_spec) -> String.equal spec.id factor_id)
      specs
  in
  match find specs with
  | Some spec -> Some spec
  | None -> find Factors.mvp_specs

(** Convert a shock's unit to decimal factor units. Native units pass through
    unchanged except [simple_return] on a log-return factor, which is converted
    with [log1p]; non-native percent shocks on log-return factors likewise map
    to [log1p]. Non-native units require a matching factor family. Return
    conventions are looked up in [specs], falling back to {!Factors.mvp_specs}
    by factor id when the caller supplies no specs (e.g. DB-loaded scenarios). *)
let normalise_units ?(specs = []) shocks =
  List.map
    (fun (s : macro_shock) ->
      let unit = shock_unit_of_string s.unit in
      let spec = find_spec specs s.factor_id in
      let is_log_return =
        match spec with
        | Some (s : Factors.factor_spec) -> s.ret_type = Factors.Log_return
        | None -> false
      in
      let out value = { s with value; unit = "decimal" } in
      match unit with
      | Native ->
          if String.equal s.unit "simple_return" && is_log_return then
            out (Float.log1p s.value)
          else out s.value
      | _ ->
          let family =
            match spec with
            | Some spec -> factor_family_of_spec spec
            | None -> (
                match factor_family_of_id s.factor_id with
                | Some family -> family
                | None ->
                    err
                      "stress: factor family unknown for %s (unit %S, expected \
                       RATE_/CRED_/VOL_/EQ_/FX_/CMD_ prefix or an explicit spec)"
                      s.factor_id s.unit)
          in
          (match (unit, family) with
          | Basis_points, Diff_factor -> out (s.value /. 10_000.)
          | Vol_points, Vol_factor -> out s.value
          | Percent, Return_factor ->
              if is_log_return then out (Float.log1p (s.value /. 100.))
              else out (s.value /. 100.)
          | _ ->
              err
                "stress: shock unit %S is invalid for factor %s (family %s)"
                s.unit s.factor_id (string_of_factor_family family)))
    shocks

type scenario = {
  id : string;
  label : string;
  kind : scenario_kind;
  horizon_days : int;
  shocks : macro_shock list;
      (** S1 specified primaries; S2: window window below *)
  window : (Calendar.date * Calendar.date) option;  (** S2 inclusive window *)
}

type scenario_def_row = {
  scenario_id : string;
  version : int;
  label : string;
  narrative : string;
  kind : string;
  horizon_days : int;
  status : string;
}
(** Row shapes of [stress_scenario_def] / [stress_scenario_shock]
    ([db/stress.sql]) for the pure DB scenario mapper. *)

type scenario_shock_row = {
  scenario_id : string;
  version : int;
  factor_id : string;
  factor_spec_version : string;
  shock_value : float;
  unit : string;
}

(** Pure mapper from DB scenario rows to {!scenario} values. By default only
    [status = "approved"] rows are considered and, per [scenario_id], only the
    latest version. Draft rows are included only when [include_drafts] is set.
    [historical] (no window table exists), [reverse] (deferred) and unknown
    kinds are rejected with a {!Stress_error} naming the scenario and kind. DB
    [horizon_days] must be >= 1 and is preserved so the scenario ages by it
    (D6). Shocks are normalised through {!normalise_units} (D7). *)
let scenario_of_rows ?(specs = []) ?(include_drafts = false) defs shocks =
  let status_allowed (d : scenario_def_row) =
    match d.status with
    | "approved" -> true
    | "draft" -> include_drafts
    | s ->
        err
          "stress: scenario %s has unknown status %S (expected approved or \
           draft)"
          d.scenario_id s
  in
  let chosen = Hashtbl.create 16 in
  List.iter
    (fun (d : scenario_def_row) ->
      if status_allowed d then
        match Hashtbl.find_opt chosen d.scenario_id with
        | Some (prev : scenario_def_row) when prev.version >= d.version -> ()
        | _ -> Hashtbl.replace chosen d.scenario_id d)
    defs;
  let selected =
    Hashtbl.to_seq_values chosen
    |> List.of_seq
    |> List.sort (fun (a : scenario_def_row) (b : scenario_def_row) ->
           String.compare a.scenario_id b.scenario_id)
  in
  List.map
    (fun (d : scenario_def_row) ->
      let kind =
        match d.kind with
        | "hypothetical" -> Hypothetical
        | "historical" ->
            err
              "stress: scenario %s has unsupported kind %S (no historical \
               window table exists)"
              d.scenario_id d.kind
        | "reverse" ->
            err
              "stress: scenario %s has unsupported kind %S (reverse stress is \
               deferred)"
              d.scenario_id d.kind
        | k ->
            err
              "stress: scenario %s has unknown kind %S (expected hypothetical)"
              d.scenario_id k
      in
      if d.horizon_days < 1 then
        err "stress: scenario %s has invalid horizon_days %d (must be >= 1)"
          d.scenario_id d.horizon_days;
      let raw_shocks =
        shocks
        |> List.filter (fun (s : scenario_shock_row) ->
               String.equal s.scenario_id d.scenario_id && s.version = d.version)
        |> List.sort (fun (a : scenario_shock_row) (b : scenario_shock_row) ->
               String.compare a.factor_id b.factor_id)
        |> List.map (fun (s : scenario_shock_row) ->
               { factor_id = s.factor_id; value = s.shock_value; unit = s.unit })
      in
      {
        id = d.scenario_id;
        label = d.label;
        kind;
        horizon_days = d.horizon_days;
        shocks = normalise_units ~specs raw_shocks;
        window = None;
      })
    selected

type generated = {
  dz : float array;  (** scaled-Z coordinates *)
  dx : float array;  (** full shock vector, original units, hierarchy order *)
}

let index_of ids id =
  match Array.find_index (String.equal id) ids with
  | Some i -> i
  | None -> err "stress: unknown factor %s" id

(** S1 conditional completion. *)
let complete (orth : Orthogonalize.t) shocks =
  let p = Array.length orth.ids in
  let specified = Array.make p None in
  List.iter
    (fun (s : macro_shock) ->
      let k = index_of orth.ids s.factor_id in
      if not (Float.is_finite s.value) then
        err "stress: shock for %s is not finite" s.factor_id;
      if Option.is_some specified.(k) then
        err "stress: duplicate shock for factor %s" s.factor_id;
      specified.(k) <- Some s.value)
    shocks;
  let dz = Array.make p 0. in
  for k = 0 to p - 1 do
    match specified.(k) with
    | None -> dz.(k) <- 0.
    | Some dxk ->
        let s = ref dxk in
        for j = 0 to k - 1 do
          s := !s -. (dz.(j) *. orth.r.(j).(k))
        done;
        dz.(k) <- !s /. orth.r.(k).(k)
  done;
  { dz; dx = Orthogonalize.z_to_shock orth dz }

(** S2 historical replay: summed daily factor changes over [start, end]. *)
let historical (fp : Factors.factor_panel) ~start ~end_ =
  let find d =
    match Array.find_index (Calendar.equal d) fp.dates with
    | Some i -> i
    | None ->
        err "stress: historical date %s not in factor panel"
          (Calendar.to_string d)
  in
  let lo = find start and hi = find end_ in
  if hi < lo then err "stress: historical window end before start";
  let p = Array.length fp.ids in
  let dx = Array.make p 0. in
  for i = lo to hi do
    for j = 0 to p - 1 do
      dx.(j) <- dx.(j) +. fp.values.(i).(j)
    done
  done;
  dx

let generate ?(specs = []) (orth : Orthogonalize.t)
    (fp : Factors.factor_panel) (sc : scenario) =
  if sc.horizon_days < 1 then err "stress: horizon_days must be >= 1";
  if
    Array.length fp.ids <> Array.length orth.ids
    || not (Array.for_all2 String.equal fp.ids orth.ids)
  then
    err "stress: factor panel / model hierarchy mismatch (ids or order differ)";
  match sc.kind with
  | Hypothetical -> complete orth (normalise_units ~specs sc.shocks)
  | Historical -> (
      match sc.window with
      | None -> err "stress: scenario %s is historical but has no window" sc.id
      | Some (start, end_) ->
          let dx = historical fp ~start ~end_ in
          { dz = Orthogonalize.shock_to_z orth dx; dx })

(* --- translation --- *)

type translated = {
  engine_shocks : (string * float) list;
      (** "EQ:<id>" | "FX:<ccy>" | "IR:<curve>:<tenor>" *)
  spread_shift : (string * float) list;  (** curve_id -> decimal shift *)
  beta_pnl : (string * float) list;  (** target_id -> linear beta P&L *)
  vol_points : float;  (** ΔVOL_EQ_VIX in points, 0 if factor absent *)
  credit_tenor_counts : (string * int) list;
      (** curve_id -> number of stray credit-tenor predictions averaged *)
}

let is_credit_curve curve_id =
  (String.length curve_id >= 7 && String.sub curve_id 0 7 = "ISSUER:")
  || (String.length curve_id >= 7 && String.sub curve_id 0 7 = "RATING:")

let curve_of_tenor_target target_id =
  match String.rindex_opt target_id ':' with
  | Some i -> String.sub target_id 0 i
  | None -> target_id

let translate ?(credit_rates = []) ?(book_curves = [])
    (model : Stress_model.model) dx =
  let ids = model.orth.ids in
  if Array.length dx <> Array.length ids then err "stress: dx width mismatch";
  let vol_points =
    match Array.find_index (String.equal "VOL_EQ_VIX") ids with
    | Some k -> dx.(k)
    | None -> 0.
  in
  let engine = ref [] and pnl = ref [] in
  let spread_map = Hashtbl.create 16 in
  let add_spread curve v =
    let cur = Hashtbl.find_opt spread_map curve |> Option.value ~default:0. in
    Hashtbl.replace spread_map curve (cur +. v)
  in
  let credit_tenor_sums = Hashtbl.create 16 in
  let credit_tenor_counts = Hashtbl.create 16 in
  let add_stray_credit_tenor curve v =
    let sum =
      Hashtbl.find_opt credit_tenor_sums curve |> Option.value ~default:0.
    in
    let n =
      Hashtbl.find_opt credit_tenor_counts curve |> Option.value ~default:0
    in
    Hashtbl.replace credit_tenor_sums curve (sum +. v);
    Hashtbl.replace credit_tenor_counts curve (n + 1)
  in
  let credit_links =
    let seen = Hashtbl.create 16 in
    List.filter
      (fun ((c : string), (b : string)) ->
        let key = c ^ "\000" ^ b in
        if Hashtbl.mem seen key then false
        else (
          Hashtbl.replace seen key ();
          true))
      credit_rates
  in
  let credits_for bench =
    List.filter_map
      (fun (c, b) -> if String.equal b bench then Some c else None)
      credit_links
  in
  List.iter
    (fun (fit : Stress_model.fit) ->
      let v = Stress_model.predict_pnl fit dx in
      pnl := (fit.target_id, v) :: !pnl;
      match fit.target_kind with
      | Stress_model.Instrument ->
          engine := ("EQ:" ^ fit.target_id, v) :: !engine
      | Stress_model.Fx -> engine := ("FX:" ^ fit.target_id, v) :: !engine
      | Stress_model.Curve_tenor ->
          let curve_id = curve_of_tenor_target fit.target_id in
          if is_credit_curve curve_id then
            (* D8: credit curves price via spread_shift, never IR vectors.
               Stray tenor targets on one credit curve are averaged per curve
               (not summed) before combining with any Credit_curve target. *)
            add_stray_credit_tenor curve_id v
          else
            let credits = credits_for curve_id in
            if credits = [] then engine := ("IR:" ^ fit.target_id, v) :: !engine
            else
              let tenor =
                match String.rindex_opt fit.target_id ':' with
                | Some i ->
                    String.sub fit.target_id (i + 1)
                      (String.length fit.target_id - i - 1)
                | None -> err "stress: malformed tenor target %s" fit.target_id
              in
              List.iter
                (fun c -> engine := ("IR:" ^ c ^ ":" ^ tenor, v) :: !engine)
                credits;
              if List.mem curve_id book_curves then
                engine := ("IR:" ^ fit.target_id, v) :: !engine
      | Stress_model.Credit_curve -> add_spread fit.target_id v
      | Stress_model.Portfolio -> ())
    model.fits;
  Hashtbl.iter
    (fun curve sum ->
      let n = Hashtbl.find credit_tenor_counts curve in
      add_spread curve (sum /. float_of_int n))
    credit_tenor_sums;
  let spread =
    Hashtbl.to_seq spread_map |> List.of_seq
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  let stray_counts =
    Hashtbl.to_seq credit_tenor_counts |> List.of_seq
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  {
    engine_shocks = List.rev !engine;
    spread_shift = spread;
    beta_pnl = List.rev !pnl;
    vol_points;
    credit_tenor_counts = stray_counts;
  }

(** Engine shock vector aligned with [factor_names]. Translated names not
    present in the engine factor set are a loud error (target/book drift). *)
let to_engine_vector (tr : translated) factor_names =
  let vec = Array.make (Array.length factor_names) 0. in
  List.iter
    (fun (name, v) ->
      match Array.find_index (String.equal name) factor_names with
      | Some j -> vec.(j) <- vec.(j) +. v
      | None -> err "stress: translated shock %s not in engine factors" name)
    tr.engine_shocks;
  vec

let generated_to_translated ?credit_rates ?book_curves model gen =
  translate ?credit_rates ?book_curves model gen.dx

(* --- JSON (scenario definitions carry in config/API payloads, P6) --- *)

open Yojson.Basic.Util

let shock_to_yojson (s : macro_shock) =
  `Assoc
    [
      ("factor_id", `String s.factor_id);
      ("value", `Float s.value);
      ("unit", `String s.unit);
    ]

let shock_of_yojson j =
  {
    factor_id = j |> member "factor_id" |> to_string;
    value = j |> member "value" |> to_number;
    unit = j |> member "unit" |> to_string;
  }

let scenario_to_yojson (sc : scenario) =
  `Assoc
    [
      ("id", `String sc.id);
      ("label", `String sc.label);
      ("kind", `String (kind_to_string sc.kind));
      ("horizon_days", `Int sc.horizon_days);
      ("shocks", `List (List.map shock_to_yojson sc.shocks));
      ( "window",
        match sc.window with
        | None -> `Null
        | Some (a, b) ->
            `List
              [ `String (Calendar.to_string a); `String (Calendar.to_string b) ]
      );
    ]

let scenario_of_yojson j =
  let kind =
    match j |> member "kind" |> to_string with
    | "hypothetical" -> Hypothetical
    | "historical" -> Historical
    | s -> err "stress: unknown scenario kind %S" s
  in
  let window =
    match j |> member "window" with
    | `Null -> None
    | `List [ `String a; `String b ] ->
        Some (Calendar.of_string a, Calendar.of_string b)
    | _ -> err "stress: bad window in scenario JSON"
  in
  {
    id = j |> member "id" |> to_string;
    label = j |> member "label" |> to_string;
    kind;
    horizon_days =
      (match j |> member "horizon_days" with `Null -> 1 | v -> to_int v);
    shocks = j |> member "shocks" |> to_list |> List.map shock_of_yojson;
    window;
  }

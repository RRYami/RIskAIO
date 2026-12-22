(** Macro factor construction from a {!Risk_core.Stress_panel.panel} (agreed
    plan D2/P2; contract v1 in [docs/stress-panel-contract.md]).

    Every factor is built by one of a small set of primitives driven by a
    declarative spec — adding a factor with an existing primitive is a spec row,
    not code. Output is a dated (T x p) matrix of daily factor changes
    (simple/log returns for price-like series, differences for yields, spreads
    and vol levels), columns ordered by a frozen hierarchy version (plan D1):
    specs whose id is absent from the hierarchy are rejected, and hierarchy
    entries with no spec are skipped (deferred factors), so the matrix width
    follows the data actually supplied. *)

exception Factor_error of string

let err fmt = Printf.ksprintf (fun s -> raise (Factor_error s)) fmt

open Risk_core

type ret_type = Simple | Log_return | Diff

type construct =
  | Weighted of {
      constituents : string list;  (** panel series_ids *)
      weights : float list;  (** normalised to sum 1; finite, non-zero sum *)
    }
  | Curve_pc of {
      series_ids : string list;  (** one per tenor, any order *)
      pc_index : int;  (** 0 = level, 1 = slope, 2 = curvature (by eigenvalue) *)
    }
  | Diff_series of string
  | Level_series of string
  | Ratio_series of { numerator : string; denominator : string }

type factor_spec = {
  id : string;
  family : string;
  construct : construct;
  ret_type : ret_type;  (** for Weighted; Curve_pc always diffs *)
  calendar : Stress_panel.calendar_policy;
  lag : int;  (** >= 0; leading values dropped after construction *)
  zscore : bool;
}

let spec_of id family construct ret_type =
  {
    id;
    family;
    construct;
    ret_type;
    calendar = Stress_panel.Intersection;
    lag = 0;
    zscore = false;
  }

type factor_panel = {
  ids : string array;  (** hierarchy order, filtered to supplied specs *)
  dates : Calendar.date array;
  values : float array array;  (** (n_dates, n_factors) daily factor changes *)
}

let factor_index fp id =
  match Array.find_index (String.equal id) fp.ids with
  | Some i -> i
  | None -> err "factors: unknown factor %s" id

let size fp = Array.length fp.ids

(** Per-series transform of an aligned levels matrix [(n, k)] -> [(n-1, k)]. *)
let transform ret_type mat =
  let n = Array.length mat in
  if n < 2 then err "factors: need >= 2 aligned observations, got %d" n;
  let k = Array.length mat.(0) in
  Array.init (n - 1) (fun i ->
      Array.init k (fun j ->
          let a = mat.(i).(j) and b = mat.(i + 1).(j) in
          match ret_type with
          | Simple ->
              if a = 0. then err "factors: zero level in simple return"
              else (b /. a) -. 1.
          | Log_return ->
              if a <= 0. || b <= 0. then
                err "factors: non-positive level in log return"
              else Float.log (b /. a)
          | Diff -> b -. a))

let zscore_vec v =
  let n = Array.length v in
  if n < 2 then err "factors: zscore needs >= 2 observations";
  let mean = Array.fold_left ( +. ) 0. v /. float_of_int n in
  let var =
    Array.fold_left (fun acc x -> acc +. ((x -. mean) ** 2.)) 0. v
    /. float_of_int (n - 1)
  in
  if var <= 0. || not (Float.is_finite var) then
    err "factors: degenerate (zero-variance) series cannot be z-scored";
  let sd = sqrt var in
  Array.map (fun x -> (x -. mean) /. sd) v

let apply_lag_z dates vec spec =
  if spec.lag < 0 then err "factors: %s lag must be >= 0" spec.id;
  let v = if spec.zscore then zscore_vec vec else vec in
  if spec.lag >= Array.length v then
    err "factors: %s lag %d consumes all %d values" spec.id spec.lag
      (Array.length v);
  let v' = Array.sub v spec.lag (Array.length v - spec.lag) in
  let dates' = Array.sub dates spec.lag (Array.length v') in
  (dates', v')

(** Build one factor: [(dates, values)] over its own constituents' calendar.
    Return/diff transforms drop the first aligned date (row i of the result is
    dated by the end of the move, [dates.(i+1)]). *)
let build_one (panel : Stress_panel.panel) (spec : factor_spec) =
  let aligned_of ids = Stress_panel.aligned panel ids ~policy:spec.calendar in
  let finish dates vec =
    let dates', v' = apply_lag_z dates vec spec in
    (dates', v')
  in
  let change_dates dates = Array.sub dates 1 (Array.length dates - 1) in
  match spec.construct with
  | Weighted { constituents; weights } ->
      (match spec.ret_type with
      | Diff ->
          err
            "factors: %s Weighted+Diff is not a primitive (use Diff_series, or \
             diffs upstream)"
            spec.id
      | _ -> ());
      if constituents = [] then err "factors: %s has no constituents" spec.id;
      if List.length constituents <> List.length weights then
        err "factors: %s weights length != constituents length" spec.id;
      if List.exists (fun w -> not (Float.is_finite w)) weights then
        err "factors: %s has non-finite weight" spec.id;
      let sw = List.fold_left ( +. ) 0. weights in
      if sw = 0. then err "factors: %s weights sum to zero" spec.id;
      let w = Array.of_list (List.map (fun x -> x /. sw) weights) in
      let dates, levels = aligned_of constituents in
      let rets = transform spec.ret_type levels in
      let col =
        Array.map
          (fun row ->
            let s = ref 0. in
            Array.iteri (fun j x -> s := !s +. (x *. w.(j))) row;
            !s)
          rets
      in
      finish (change_dates dates) col
  | Curve_pc { series_ids; pc_index } ->
      if series_ids = [] then err "factors: %s has no tenor series" spec.id;
      if pc_index < 0 || pc_index >= List.length series_ids then
        err "factors: %s pc_index %d out of range [0,%d)" spec.id pc_index
          (List.length series_ids);
      let dates, levels = aligned_of series_ids in
      let diffs = transform Diff levels in
      let k = List.length series_ids in
      let vals, vecs = Stats.eigh_sym (Stats.sample_covariance diffs) in
      let order =
        Array.init k Fun.id |> Array.to_list
        |> List.sort (fun a b -> Float.compare vals.(b) vals.(a))
      in
      let t = List.nth order pc_index in
      (* Sign-normalise: largest absolute loading positive (run.ml recipe). *)
      let amax = ref 0. in
      for i = 0 to k - 1 do
        let v = abs_float vecs.(i).(t) in
        if v > !amax then amax := v
      done;
      let sgn = if !amax >= 0. then 1. else -1. in
      let col =
        Array.map
          (fun row ->
            let s = ref 0. in
            for j = 0 to k - 1 do
              s := !s +. (row.(j) *. (sgn *. vecs.(j).(t)))
            done;
            !s)
          diffs
      in
      finish (change_dates dates) col
  | Diff_series sid ->
      let dates, levels = aligned_of [ sid ] in
      let col = Array.map (fun r -> r.(0)) (transform Diff levels) in
      finish (change_dates dates) col
  | Level_series sid ->
      let dates, levels = aligned_of [ sid ] in
      finish dates (Array.map (fun r -> r.(0)) levels)
  | Ratio_series { numerator; denominator } ->
      let dates, levels = aligned_of [ numerator; denominator ] in
      let col =
        Array.map
          (fun r ->
            if r.(1) = 0. then err "factors: %s zero denominator level" spec.id
            else r.(0) /. r.(1))
          levels
      in
      finish dates col

(** Build all [specs] and align outputs on the intersection of their date axes,
    columns in [hierarchy] order. *)
let build_panel (panel : Stress_panel.panel) specs ~hierarchy =
  if specs = [] then err "factors: no specs supplied";
  List.iter
    (fun spec ->
      if not (List.mem spec.id hierarchy) then
        err
          "factors: factor %s is not in the hierarchy (add via a new hierarchy \
           version)"
          spec.id)
    specs;
  if
    List.length (List.sort_uniq String.compare (List.map (fun s -> s.id) specs))
    <> List.length specs
  then err "factors: duplicate factor ids in specs";
  let built =
    List.map
      (fun spec ->
        let dates, col = build_one panel spec in
        (spec.id, dates, col))
      specs
  in
  let lookup = Hashtbl.create 256 in
  List.iter
    (fun (id, dates, col) ->
      Array.iteri
        (fun i d -> Hashtbl.replace lookup (id, Calendar.to_ordinal d) col.(i))
        dates)
    built;
  let built_ids = List.map (fun (id, _, _) -> id) built in
  let ordered_ids =
    List.filter (fun id -> List.mem id built_ids) hierarchy |> Array.of_list
  in
  let first_dates =
    match built with (_, d, _) :: _ -> d | [] -> assert false
  in
  let common =
    Array.to_list first_dates
    |> List.filter (fun d ->
        Array.for_all
          (fun id -> Hashtbl.mem lookup (id, Calendar.to_ordinal d))
          ordered_ids)
  in
  if common = [] then err "factors: factor date axes have empty intersection";
  let values =
    Array.of_list
      (List.map
         (fun d ->
           Array.map
             (fun id -> Hashtbl.find lookup (id, Calendar.to_ordinal d))
             ordered_ids)
         common)
  in
  { ids = ordered_ids; dates = Array.of_list common; values }

(* --- MVP spec set + frozen hierarchy H1 (plan D1/D2) --- *)

let h1_hierarchy =
  [
    "EQ_WORLD";
    "FX_USD_BASKET";
    "FX_EUR_BASKET";
    "FX_EM_BASKET";
    "FX_CARRY";
    "FX_VALUE";
    "FX_TS_MOM";
    "FX_CS_MOM";
    "EQ_EUROPE";
    "EQ_ASIA_EX_JP";
    "EQ_LATAM";
    "EQ_MEA";
    "EQ_US";
    "EQ_JP";
    "EQ_UK";
    "EQ_CN_HK";
    "RATE_USD_LEVEL";
    "RATE_EUR_LEVEL";
    "RATE_GBP_LEVEL";
    "RATE_JPY_LEVEL";
    "RATE_USD_SLOPE";
    "RATE_EUR_SLOPE";
    "RATE_GBP_SLOPE";
    "RATE_JPY_SLOPE";
    "RATE_USD_CURV";
    "RATE_EUR_CURV";
    "RATE_GBP_CURV";
    "RATE_JPY_CURV";
    "CRED_IG";
    "CRED_HY";
    (* rating buckets CRED_AAA..CCC are beta-mapped derivations, not shocks *)
    "VOL_EQ_VIX";
    "VOL_EQ_TERM";
    "VOL_RATES";
    "VOL_FX";
    "CMD_OIL";
    "CMD_GAS";
    "CMD_METALS";
    "CMD_AGRI";
    "EQ_STYLE_VALUE";
    "EQ_STYLE_MOM";
    "EQ_STYLE_SIZE";
    "EQ_STYLE_QUALITY";
    "EQ_STYLE_LOWVOL";
    "EQ_STYLE_LEVERAGE";
    "EQ_SEC_FIN";
    "EQ_SEC_ENERGY";
    "EQ_SEC_TECH";
    "EQ_SEC_HEALTH";
    "EQ_SEC_INDUSTRIALS";
    "EQ_SEC_MATERIALS";
    "EQ_SEC_CONSUMER";
    "EQ_SEC_UTIL_RE";
  ]

let mvp_specs =
  let tenors = [ "3M"; "2Y"; "5Y"; "10Y"; "30Y" ] in
  let rates =
    List.concat_map
      (fun bloc ->
        let series =
          List.map (fun t -> Printf.sprintf "YLD:%s:%s" bloc t) tenors
        in
        [
          spec_of
            (Printf.sprintf "RATE_%s_LEVEL" bloc)
            "rates"
            (Curve_pc { series_ids = series; pc_index = 0 })
            Diff;
          spec_of
            (Printf.sprintf "RATE_%s_SLOPE" bloc)
            "rates"
            (Curve_pc { series_ids = series; pc_index = 1 })
            Diff;
          spec_of
            (Printf.sprintf "RATE_%s_CURV" bloc)
            "rates"
            (Curve_pc { series_ids = series; pc_index = 2 })
            Diff;
        ])
      [ "USD"; "EUR"; "GBP"; "JPY" ]
  in
  [
    (* Equal weights: synthetic placeholder until the database service
       supplies index market caps (contract Q4); a spec row, not code. *)
    spec_of "EQ_WORLD" "equity"
      (Weighted
         {
           constituents =
             [ "IDX:SPX"; "IDX:SXXP"; "IDX:TOPIX"; "IDX:FTSE"; "IDX:HSI" ];
           weights = [ 0.2; 0.2; 0.2; 0.2; 0.2 ];
         })
      Simple;
    spec_of "FX_USD_BASKET" "fx"
      (Weighted { constituents = [ "FX:USD" ]; weights = [ 1. ] })
      Simple;
    spec_of "FX_EUR_BASKET" "fx"
      (Weighted
         { constituents = [ "FX:GBP"; "FX:JPY" ]; weights = [ 0.5; 0.5 ] })
      Simple;
    spec_of "EQ_EUROPE" "equity"
      (Weighted { constituents = [ "IDX:SXXP" ]; weights = [ 1. ] })
      Simple;
    spec_of "EQ_US" "equity"
      (Weighted { constituents = [ "IDX:SPX" ]; weights = [ 1. ] })
      Simple;
    spec_of "EQ_JP" "equity"
      (Weighted { constituents = [ "IDX:TOPIX" ]; weights = [ 1. ] })
      Simple;
  ]
  @ rates
  @ [
      spec_of "CRED_IG" "credit" (Diff_series "SPRD:IG_USD") Diff;
      spec_of "CRED_HY" "credit" (Diff_series "SPRD:HY_USD") Diff;
      spec_of "VOL_EQ_VIX" "vol" (Diff_series "VOL:VIX") Diff;
      spec_of "CMD_OIL" "commodity"
        (Weighted { constituents = [ "FUT:OIL" ]; weights = [ 1. ] })
        Simple;
    ]

(* --- JSON (registry/persistence representation, plan D7) --- *)

let ret_type_to_string = function
  | Simple -> "simple"
  | Log_return -> "log"
  | Diff -> "diff"

let construct_to_yojson = function
  | Weighted { constituents; weights } ->
      `Assoc
        [
          ("tag", `String "weighted");
          ("constituents", `List (List.map (fun s -> `String s) constituents));
          ("weights", `List (List.map (fun w -> `Float w) weights));
        ]
  | Curve_pc { series_ids; pc_index } ->
      `Assoc
        [
          ("tag", `String "curve_pc");
          ("series_ids", `List (List.map (fun s -> `String s) series_ids));
          ("pc_index", `Int pc_index);
        ]
  | Diff_series sid ->
      `Assoc [ ("tag", `String "diff_series"); ("series_id", `String sid) ]
  | Level_series sid ->
      `Assoc [ ("tag", `String "level_series"); ("series_id", `String sid) ]
  | Ratio_series { numerator; denominator } ->
      `Assoc
        [
          ("tag", `String "ratio_series");
          ("numerator", `String numerator);
          ("denominator", `String denominator);
        ]

let calendar_to_string = function
  | Stress_panel.Intersection -> "intersection"
  | Stress_panel.Union_ffill -> "union_ffill"

let spec_to_yojson (spec : factor_spec) =
  `Assoc
    [
      ("id", `String spec.id);
      ("family", `String spec.family);
      ("construct", construct_to_yojson spec.construct);
      ("return_type", `String (ret_type_to_string spec.ret_type));
      ("calendar", `String (calendar_to_string spec.calendar));
      ("lag", `Int spec.lag);
      ("zscore", `Bool spec.zscore);
    ]

let specs_to_yojson specs = `List (List.map spec_to_yojson specs)

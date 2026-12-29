(** Macro factor construction from a {!Risk_core.Stress_panel.panel} (agreed
    plan D2/P2; contract v1 in [docs/stress-panel-contract.md]).

    Every factor is built by one of a small set of primitives driven by a
    declarative spec — adding a factor with an existing primitive is a spec row,
    not code. Output is a dated (T x p) matrix of daily factor changes
    (simple/log returns for price-like series, differences for yields, spreads
    and vol levels), columns ordered by a frozen hierarchy version (plan D1):
    specs whose id is absent from the hierarchy are rejected, and hierarchy
    entries with no spec are skipped (deferred factors), so the matrix width
    follows the data actually supplied.

    [Curve_pc] sign conventions (chosen by the sign of the eigenvector's
    loadings, independent of [series_ids] order):
    - level ([pc_index = 0]): largest-magnitude loading positive;
    - slope ([pc_index = 1]): steepening positive, i.e. loading at the longest
      tenor minus loading at the shortest tenor > 0;
    - curvature ([pc_index = 2]): belly positive, i.e. the middle tenor in
      maturity order has a positive loading (positive curvature raises the belly
      relative to the wings);
    - higher components ([pc_index >= 3]): largest-magnitude loading positive.

    Tenors are the tokens after the last [':'] of each series id, parsed as
    [<number><D|W|M|Y>] into years and ordered by maturity regardless of the
    supplied [series_ids] order. If any tenor is unparseable, two tenors share a
    maturity, or the deciding slope/curvature loading is ~0, the sign falls back
    to the signed largest-magnitude rule. *)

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
  | Level_series of string  (** returns levels of the series, not returns/diffs *)
  | Ratio_series of { numerator : string; denominator : string }
      (** returns levels: the ratio of the two series levels *)

type factor_spec = {
  id : string;
  family : string;
  construct : construct;
  ret_type : ret_type;  (** for Weighted; Curve_pc always diffs *)
  calendar : Stress_panel.calendar_policy;
  drop_leading : int;  (** >= 0; leading elements dropped after construction *)
  zscore : bool;
}

let spec_of id family construct ret_type =
  {
    id;
    family;
    construct;
    ret_type;
    calendar = Stress_panel.Intersection;
    drop_leading = 0;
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

let drop_leading dates vec spec =
  if spec.drop_leading < 0 then
    err "factors: %s drop_leading must be >= 0" spec.id;
  let v = if spec.zscore then zscore_vec vec else vec in
  if spec.drop_leading >= Array.length v then
    err "factors: %s drop_leading %d consumes all %d values" spec.id
      spec.drop_leading (Array.length v);
  let v' =
    Array.sub v spec.drop_leading (Array.length v - spec.drop_leading)
  in
  let dates' = Array.sub dates spec.drop_leading (Array.length v') in
  (dates', v')

(** Parse the tenor token after the last [':'] of a series id (e.g.
    ["YLD:USD:3M"] -> ["3M"]) into years. Returns [None] if the id has no colon,
    the token is not [<number><D|W|M|Y>], or the number is not a positive finite
    value. *)
let parse_tenor_years sid =
  match String.rindex_opt sid ':' with
  | None -> None
  | Some idx -> (
      let tok = String.sub sid (idx + 1) (String.length sid - idx - 1) in
      if String.length tok < 2 then None
      else
        let n = String.length tok in
        let num = String.sub tok 0 (n - 1) in
        let mult =
          match tok.[n - 1] with
          | 'D' -> Some (1. /. 365.)
          | 'W' -> Some (7. /. 365.)
          | 'M' -> Some (1. /. 12.)
          | 'Y' -> Some 1.
          | _ -> None
        in
        match mult with
        | None -> None
        | Some mult -> (
            try
              let x = float_of_string num in
              if Float.is_finite x && x > 0. then Some (x *. mult) else None
            with Failure _ -> None))

(** Indices of [series_ids] ordered by parsed tenor maturity, or [None] when any
    tenor is unparseable or two tenors have the same maturity. *)
let tenor_order_of series_ids =
  let arr = Array.of_list series_ids in
  let n = Array.length arr in
  let maturities = Array.make n 0. in
  let ok = ref true in
  Array.iteri
    (fun j sid ->
      match parse_tenor_years sid with
      | Some m -> maturities.(j) <- m
      | None -> ok := false)
    arr;
  if not !ok then None
  else
    let order =
      Array.init n Fun.id |> Array.to_list
      |> List.sort (fun a b -> Float.compare maturities.(a) maturities.(b))
    in
    let rec has_duplicate = function
      | a :: (b :: _ as rest) ->
          if Float.equal maturities.(a) maturities.(b) then true
          else has_duplicate rest
      | _ -> false
    in
    if has_duplicate order then None else Some (Array.of_list order)

(** Signed largest-magnitude loading rule (same as [Run.pca_curves]). *)
let signed_largest_sign loading =
  let amax = ref 0. in
  Array.iter (fun v -> if abs_float v > abs_float !amax then amax := v) loading;
  if !amax >= 0. then 1. else -1.

(** Choose the eigenvector sign for [pc_index] given a loading vector indexed
    like [series_ids]. [tenor_order] is [Some] only when tenors are parseable
    and distinct. *)
let pc_sign ~pc_index ~tenor_order loading =
  let fallback () = signed_largest_sign loading in
  match (pc_index, tenor_order) with
  | 1, Some order ->
      let short = loading.(order.(0)) in
      let long = loading.(order.(Array.length order - 1)) in
      let diff = long -. short in
      if abs_float diff < 1e-12 then fallback ()
      else if diff > 0. then 1.
      else -1.
  | 2, Some order ->
      let belly = loading.(order.((Array.length order - 1) / 2)) in
      if abs_float belly < 1e-12 then fallback ()
      else if belly > 0. then 1.
      else -1.
  | _ -> fallback ()

(** Build one factor: [(dates, values)] over its own constituents' calendar.
    Return/diff transforms drop the first aligned date (row i of the result is
    dated by the end of the move, [dates.(i+1)]). *)
let build_one (panel : Stress_panel.panel) (spec : factor_spec) =
  let aligned_of ids = Stress_panel.aligned panel ids ~policy:spec.calendar in
  let finish dates vec =
    let dates', v' = drop_leading dates vec spec in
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
      let loadings = Array.init k (fun j -> vecs.(j).(t)) in
      let tenor_order = tenor_order_of series_ids in
      let sgn = pc_sign ~pc_index ~tenor_order loadings in
      let oriented = Array.map (fun v -> sgn *. v) loadings in
      let col =
        Array.map
          (fun row ->
            let s = ref 0. in
            for j = 0 to k - 1 do
              s := !s +. (row.(j) *. oriented.(j))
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
      (* Returns levels (not returns/diffs). *)
      let dates, levels = aligned_of [ sid ] in
      finish dates (Array.map (fun r -> r.(0)) levels)
  | Ratio_series { numerator; denominator } ->
      (* Returns levels: the ratio of the two series levels. *)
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
    (* Macro equity, FX-basket and oil factors use log returns so they share
       units with the instrument/FX stress targets (D11): a -20% level move
       enters the factor as ln(0.8) = -0.22314 and a macro shock is directly
       a log shock. *)
    spec_of "EQ_WORLD" "equity"
      (Weighted
         {
           constituents =
             [ "IDX:SPX"; "IDX:SXXP"; "IDX:TOPIX"; "IDX:FTSE"; "IDX:HSI" ];
           weights = [ 0.2; 0.2; 0.2; 0.2; 0.2 ];
         })
      Log_return;
    spec_of "FX_USD_BASKET" "fx"
      (Weighted { constituents = [ "FX:USD" ]; weights = [ 1. ] })
      Log_return;
    spec_of "FX_EUR_BASKET" "fx"
      (Weighted
         { constituents = [ "FX:GBP"; "FX:JPY" ]; weights = [ 0.5; 0.5 ] })
      Log_return;
    spec_of "EQ_EUROPE" "equity"
      (Weighted { constituents = [ "IDX:SXXP" ]; weights = [ 1. ] })
      Log_return;
    spec_of "EQ_US" "equity"
      (Weighted { constituents = [ "IDX:SPX" ]; weights = [ 1. ] })
      Log_return;
    spec_of "EQ_JP" "equity"
      (Weighted { constituents = [ "IDX:TOPIX" ]; weights = [ 1. ] })
      Log_return;
  ]
  @ rates
  @ [
      spec_of "CRED_IG" "credit" (Diff_series "SPRD:IG_USD") Diff;
      spec_of "CRED_HY" "credit" (Diff_series "SPRD:HY_USD") Diff;
      spec_of "VOL_EQ_VIX" "vol" (Diff_series "VOL:VIX") Diff;
      spec_of "CMD_OIL" "commodity"
        (Weighted { constituents = [ "FUT:OIL" ]; weights = [ 1. ] })
        Log_return;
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
      (* The "lag" wire key is kept stable for spec_hash compatibility of
         persisted definitions (see stress_spec_version in lib/api/pg.ml). *)
      ("lag", `Int spec.drop_leading);
      ("zscore", `Bool spec.zscore);
    ]

let specs_to_yojson specs = `List (List.map spec_to_yojson specs)

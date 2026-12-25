(** Auto-construction of stress-model targets from a market bundle and the
    end-to-end macro fit pipeline (agreed plan P6, D4).

    Targets (all aligned onto the factor panel's common dates):
    - Instrument: daily log returns of closes ([EQ:] shocks are log).
    - Fx: daily log returns of [rate_to_eur] (non-EUR currencies in book).
    - Curve_tenor: daily diffs of zero rates for SWAP/GOV curves. Credit curves
      also emit the benchmark curve's tenor targets (resolved via
      {!Curve_policy.Corp_credit_benchmark}: configured ICE BofA curve when
      present, else the risk-free proxy), once per distinct benchmark and never
      duplicating an existing target id.
    - Credit_curve: daily diffs of the tenor-mean spread of each ISSUER/RATING
      curve over its credit benchmark curve (D8: the residual spread prices via
      [spread_shift]; the benchmark tenor targets feed the rates leg onto the
      credit curve's IR factors). Portfolio targets are not auto-built in v1
      (they need per-day repricing, like the backtest); callers may append them
      manually. *)

exception Macro_fit_error of string

let err fmt = Printf.ksprintf (fun s -> raise (Macro_fit_error s)) fmt

open Risk_core

type fit_result = {
  model : Stress_model.model;
  factor_panel : Factors.factor_panel;
  targets : Stress_model.target list;
  specs : Factors.factor_spec list;
  hierarchy_version : string;
  data_vintage : string;
  cv_scheme : string;
}

let to_run_macro (r : fit_result) : Run.macro_stress =
  {
    Run.model = r.model;
    factor_panel = r.factor_panel;
    specs = r.specs;
    hierarchy_version = r.hierarchy_version;
    data_vintage = r.data_vintage;
    cv_scheme = r.cv_scheme;
  }

let ordinal d = Calendar.to_ordinal d

let is_credit_curve cid =
  (String.length cid >= 7 && String.sub cid 0 7 = "ISSUER:")
  || (String.length cid >= 7 && String.sub cid 0 7 = "RATING:")

let credit_benchmark_id ~curve_policy curve_table cid =
  match
    Curve_policy.resolve_credit_benchmark ~config:curve_policy curve_table cid
  with
  | Ok id -> id
  | Error (`Bad_curve c) -> err "macro_fit: cannot parse ccy from curve %s" c
  | Error (`Missing_benchmark (ccy, candidates)) ->
      err "macro_fit: %s"
        (Curve_policy.format_missing ~role_label:"credit benchmark" ~ccy
           ~candidates)

(** [(credit_curve_id, benchmark_curve_id)] for every ISSUER/RATING curve in the
    book, using the bundle's curve ids and the D4 benchmark resolution. Loud
    when no benchmark curve exists. *)
let credit_rate_links ?(curve_policy = Curve_policy.default_config)
    (bundle : Marketdata.bundle) (book : Pricing.book) =
  let curve_table =
    Curve_policy.curve_table_of_ids
      (List.map (fun (r : Marketdata.curve_row) -> r.curve_id) bundle.curves)
  in
  Pricing.curve_ids book
  |> List.filter is_credit_curve
  |> List.sort_uniq String.compare
  |> List.map (fun cid ->
         (cid, credit_benchmark_id ~curve_policy curve_table cid))

let sorted_series_of rows key_of val_of id =
  rows
  |> List.filter_map (fun r ->
         if String.equal (key_of r) id then Some (val_of r) else None)
  |> List.sort (fun (a, _) (b, _) -> Calendar.compare a b)

let change_map ~log series =
  let tbl = Hashtbl.create 1024 in
  let rec go prev = function
    | [] -> ()
    | (d, v) :: rest ->
        (match prev with
         | None -> ()
         | Some pv ->
             let c =
               if log then (
                 if pv <= 0. || v <= 0. then
                   err "macro_fit: non-positive level for log return on %s"
                     (Calendar.to_string d);
                 Float.log (v /. pv))
               else v -. pv
             in
             Hashtbl.replace tbl (ordinal d) c);
        go (Some v) rest
  in
  go None series;
  tbl

type raw_target = {
  kind : Stress_model.target_kind;
  id : string;
  tbl : (int, float) Hashtbl.t;
}

let build_targets ?(curve_policy = Curve_policy.default_config)
    (bundle : Marketdata.bundle) (book : Pricing.book)
    (fp : Factors.factor_panel) =
  let curve_table =
    Curve_policy.curve_table_of_ids
      (List.map (fun (r : Marketdata.curve_row) -> r.curve_id) bundle.curves)
  in
  let price_series iid =
    sorted_series_of bundle.prices
      (fun (r : Marketdata.price_row) -> r.instrument_id)
      (fun (r : Marketdata.price_row) -> (r.date, Money.float_of r.close))
      iid
  in
  let fx_series ccy =
    sorted_series_of bundle.fx
      (fun (r : Marketdata.fx_row) -> r.currency)
      (fun (r : Marketdata.fx_row) -> (r.date, Money.float_of r.rate_to_eur))
      ccy
  in
  let curve_series cid tenor =
    sorted_series_of bundle.curves
      (fun (r : Marketdata.curve_row) -> r.curve_id ^ ":" ^ r.tenor)
      (fun (r : Marketdata.curve_row) -> (r.date, r.zero_rate))
      (cid ^ ":" ^ tenor)
  in
  let tenors = List.map fst Marketdata.tenors in
  let instrument_targets =
    List.map
      (fun iid ->
        match price_series iid with
        | [] -> err "macro_fit: no price history for instrument %s" iid
        | s ->
            {
              kind = Stress_model.Instrument;
              id = iid;
              tbl = change_map ~log:true s;
            })
      (Pricing.equity_ids book)
  in
  let fx_targets =
    List.filter_map
      (fun ccy ->
        if String.equal ccy Marketdata.base_currency then None
        else
          match fx_series ccy with
          | [] -> err "macro_fit: no fx history for %s" ccy
          | s ->
              Some
                {
                  kind = Stress_model.Fx;
                  id = ccy;
                  tbl = change_map ~log:true s;
                })
      (Pricing.currencies book)
  in
  let credit_target cid =
    let swap_id = credit_benchmark_id ~curve_policy curve_table cid in
    let sum_n_tbl = Hashtbl.create 1024 in
    List.iter
      (fun tenor ->
        let credited = curve_series cid tenor in
        let swap_by_date =
          curve_series swap_id tenor
          |> List.map (fun (d, v) -> (ordinal d, v))
          |> List.to_seq |> Hashtbl.of_seq
        in
        List.iter
          (fun (d, z) ->
            match Hashtbl.find_opt swap_by_date (ordinal d) with
            | None -> ()
            | Some zs ->
                let k = ordinal d in
                let sum_n =
                  Hashtbl.find_opt sum_n_tbl k
                  |> Option.value ~default:(0., 0)
                in
                Hashtbl.replace sum_n_tbl k
                  (fst sum_n +. (z -. zs), snd sum_n + 1))
          credited)
      tenors;
    let levels =
      Hashtbl.to_seq sum_n_tbl |> List.of_seq
      |> List.map (fun (k, (sum, n)) -> (k, sum /. float_of_int n))
      |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
    in
    if levels = [] then
      err "macro_fit: no overlapping spread history for curve %s vs %s" cid
        swap_id;
    let tbl = Hashtbl.create 1024 in
    let rec go prev = function
      | [] -> ()
      | (k, v) :: rest ->
          (match prev with
           | Some pv -> Hashtbl.replace tbl k (v -. pv)
           | None -> ());
          go (Some v) rest
    in
    go None levels;
    { kind = Stress_model.Credit_curve; id = cid; tbl }
  in
  let curve_tenor_target cid tenor =
    match curve_series cid tenor with
    | [] -> err "macro_fit: no curve history for %s:%s" cid tenor
    | s ->
        {
          kind = Stress_model.Curve_tenor;
          id = cid ^ ":" ^ tenor;
          tbl = change_map ~log:false s;
        }
  in
  let book_curve_ids = Pricing.curve_ids book in
  let curve_targets =
    List.concat_map
      (fun cid ->
        if is_credit_curve cid then [ credit_target cid ]
        else List.map (curve_tenor_target cid) tenors)
      book_curve_ids
  in
  let seen = Hashtbl.create 256 in
  List.iter (fun (t : raw_target) -> Hashtbl.replace seen t.id ()) curve_targets;
  let benchmark_ids =
    book_curve_ids
    |> List.filter is_credit_curve
    |> List.map (fun cid -> credit_benchmark_id ~curve_policy curve_table cid)
    |> List.sort_uniq String.compare
  in
  let curve_targets =
    curve_targets
    @ List.concat_map
        (fun bid ->
          List.filter_map
            (fun tenor ->
              let id = bid ^ ":" ^ tenor in
              if Hashtbl.mem seen id then None
              else (
                Hashtbl.replace seen id ();
                Some (curve_tenor_target bid tenor)))
            tenors)
        benchmark_ids
  in
  let raw_targets = instrument_targets @ fx_targets @ curve_targets in
  if raw_targets = [] then err "macro_fit: book produced no stress targets";
  let date_index =
    Array.mapi (fun i d -> (ordinal d, i)) fp.dates
    |> Array.to_list |> List.to_seq |> Hashtbl.of_seq
  in
  let common =
    Array.to_list fp.dates
    |> List.filter (fun d ->
           List.for_all
             (fun (t : raw_target) -> Hashtbl.mem t.tbl (ordinal d))
             raw_targets)
  in
  if List.length common < 10 then
    err "macro_fit: only %d common dates across panel and book targets"
      (List.length common);
  let aligned_fp =
    {
      fp with
      dates = Array.of_list common;
      values =
        Array.of_list
          (List.map
             (fun d -> fp.values.(Hashtbl.find date_index (ordinal d)))
             common);
    }
  in
  let targets =
    List.map
      (fun (t : raw_target) ->
        Stress_model.
          {
            kind = t.kind;
            id = t.id;
            y =
              Array.of_list
                (List.map (fun d -> Hashtbl.find t.tbl (ordinal d)) common);
          })
      raw_targets
  in
  (aligned_fp, targets)

let default_grid = [ 0.; 0.003; 0.01; 0.03; 0.1; 0.3; 1.; 3. ]

let fit_from_panel (panel : Stress_panel.panel) (bundle : Marketdata.bundle)
    (book : Pricing.book) ~base_currency ~grid ~min_train ~n_folds =
  let _ = base_currency in
  let fp0 =
    Factors.build_panel panel Factors.mvp_specs
      ~hierarchy:Factors.h1_hierarchy
  in
  let fp, targets = build_targets bundle book fp0 in
  let t = Array.length fp.dates in
  let p = Factors.size fp in
  let min_train = min min_train (max (p + 2) (t / 2)) |> max (p + 2) in
  if t <= min_train then
    err "macro_fit: %d aligned rows too few for min_train %d (p=%d)" t
      min_train p;
  let model = Stress_model.fit_model fp targets ~grid ~min_train ~n_folds in
  {
    model;
    factor_panel = fp;
    targets;
    specs = Factors.mvp_specs;
    hierarchy_version = "H1";
    data_vintage =
      Printf.sprintf "%s@v%d" panel.vintage
        panel.Stress_panel.contract_version;
    cv_scheme = Printf.sprintf "expanding-window:%d-fold" n_folds;
  }

let fit_from_panel_defaults panel bundle book ~base_currency =
  fit_from_panel panel bundle book ~base_currency ~grid:default_grid
    ~min_train:250 ~n_folds:5

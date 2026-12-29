(** RIS-26 server-side macro-stress loader.

    The API worker loads raw macro panel observations from persisted Postgres
    factor data ({!Stress_pg.load_factor_observations}, backed by
    [v_factor_observations]) for a data vintage available at the run's [as_of].
    This module is pure apart from the optional Lwt source adapter: it selects a
    vintage, materialises a {!Risk_core.Stress_panel.panel}, and builds the
    {!Risk_engine.Run.macro_stress} by reusing
    {!Risk_engine.Macro_fit.fit_from_panel_defaults} / [to_run_macro], exactly
    as the CLI [stress-fit] path does. The engine stays free of database imports
    (ADR-007). *)

open Risk_core
open Risk_engine

exception Macro_error of string

let err fmt = Printf.ksprintf (fun s -> raise (Macro_error s)) fmt

type factor_row = Stress_pg.factor_observation = {
  factor_id : string;
  spec_version : string;
  data_vintage : string;
  date : Calendar.date;
  level : float option;
  ret : float option;
}

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let has_prefix prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

let iso_date_opt s =
  try Some (Calendar.of_string s) with Calendar.Invalid_date _ -> None

let after s =
  let n = String.length s in
  if n >= 8 && String.sub s 0 2 = "IDX:" then Some (String.sub s 4 (n - 4))
  else None

(** Synthesised panel metadata for a persisted raw series id. The
    [factor_observations] table has no currency/unit columns; the series-id
    conventions from [docs/stress-panel-contract.md] determine the metadata.
    Both the row and its meta use the same values, so validation stays exact. *)
let meta_of_series_id (series_id : string) : Stress_panel.series_meta =
  let name = series_id in
  let family, currency, unit, quote_convention =
    if has_prefix "IDX:" series_id then
      let ccy =
        match after series_id with
        | Some "SXXP" -> "EUR"
        | Some "TOPIX" -> "JPY"
        | Some "FTSE" -> "GBP"
        | Some "HSI" -> "HKD"
        | _ -> "USD"
      in
      ("equity_index", ccy, "index_level", "")
    else if has_prefix "FX:" series_id then
      ("fx", "EUR", "fx_rate", "EUR per 1 unit of currency")
    else if has_prefix "YLD:" series_id then
      let ccy =
        match String.split_on_char ':' series_id with
        | _ :: bloc :: _ -> bloc
        | _ -> "USD"
      in
      ("rates", ccy, "yield", "")
    else if has_prefix "SPRD:" series_id then
      let ccy =
        if
          String.length series_id >= 3
          && String.sub series_id (String.length series_id - 3) 3 = "USD"
        then "USD"
        else if
          String.length series_id >= 3
          && String.sub series_id (String.length series_id - 3) 3 = "EUR"
        then "EUR"
        else "USD"
      in
      ("credit", ccy, "spread", "")
    else if has_prefix "VOL:" series_id then ("vol", "USD", "vol_pct", "")
    else if has_prefix "FUT:" series_id then ("commodity", "USD", "price", "")
    else ("other", "USD", "index_level", "")
  in
  {
    Stress_panel.series_id;
    name;
    family;
    currency;
    unit;
    freq = "D";
    adjustment = "synthetic";
    source = "v_factor_observations";
    quote_convention;
  }

let preferred_spec_version ~spec_version rows =
  if
    List.exists
      (fun (r : factor_row) -> String.equal r.spec_version spec_version)
      rows
  then spec_version
  else
    List.fold_left
      (fun acc (r : factor_row) ->
        match acc with
        | None -> Some r.spec_version
        | Some v ->
            if String.compare r.spec_version v > 0 then Some r.spec_version
            else Some v)
      None rows
    |> Option.value ~default:spec_version

(** Pick the persisted vintage available at [as_of]. Rows after [as_of] are
    never visible; an ISO-date vintage label after [as_of] is not available.
    Ties are resolved deterministically (later max observation date, then
    vintage label). *)
let select_vintage ~as_of rows =
  let rows_with_level =
    List.filter (fun (r : factor_row) -> Option.is_some r.level) rows
  in
  if rows_with_level = [] then
    err
      "config.stress_macro: no macro panel levels available (persisted factor \
       observations are empty)";
  let by_vintage = Hashtbl.create 8 in
  List.iter
    (fun (r : factor_row) ->
      let cur =
        Hashtbl.find_opt by_vintage r.data_vintage |> Option.value ~default:[]
      in
      Hashtbl.replace by_vintage r.data_vintage (r :: cur))
    rows_with_level;
  let candidates =
    Hashtbl.fold
      (fun vintage vrows acc ->
        let vintage_ok =
          match iso_date_opt vintage with
          | Some d -> Calendar.compare d as_of <= 0
          | None -> true
        in
        let visible =
          List.filter
            (fun (r : factor_row) -> Calendar.compare r.date as_of <= 0)
            vrows
        in
        if (not vintage_ok) || visible = [] then acc
        else
          let max_date =
            List.fold_left
              (fun acc (r : factor_row) ->
                match acc with
                | None -> Some r.date
                | Some d ->
                    if Calendar.compare r.date d > 0 then Some r.date else acc)
              None visible
            |> Option.get
          in
          let rank_date =
            match iso_date_opt vintage with Some d -> d | None -> max_date
          in
          (rank_date, max_date, vintage, vrows) :: acc)
      by_vintage []
  in
  match
    List.sort
      (fun (rd1, md1, v1, _) (rd2, md2, v2, _) ->
        let c = Calendar.compare rd2 rd1 in
        if c <> 0 then c
        else
          let c = Calendar.compare md2 md1 in
          if c <> 0 then c else String.compare v2 v1)
      candidates
  with
  | (_, _, vintage, vrows) :: _ -> (vintage, vrows)
  | [] ->
      let max_date =
        List.fold_left
          (fun acc (r : factor_row) ->
            match acc with
            | None -> Some r.date
            | Some d ->
                if Calendar.compare r.date d > 0 then Some r.date else acc)
          None rows_with_level
      in
      err
        "config.stress_macro: no macro panel vintage available at as_of %s \
         (data has rows up to %s)"
        (Calendar.to_string as_of)
        (match max_date with Some d -> Calendar.to_string d | None -> "n/a")

let panel_of_rows ?(spec_version = Pg.stress_spec_version) ~as_of rows :
    Stress_panel.panel =
  if rows = [] then
    err
      "config.stress_macro: missing macro panel data (no persisted factor \
       observations available at as_of %s)"
      (Calendar.to_string as_of);
  let vintage, vrows = select_vintage ~as_of rows in
  let vrows =
    List.filter
      (fun (r : factor_row) -> Calendar.compare r.date as_of <= 0)
      vrows
  in
  (* Choose one spec version per series within the selected vintage: prefer
     the current persisted version, else the newest available label. *)
  let by_factor = Hashtbl.create 64 in
  List.iter
    (fun (r : factor_row) ->
      let cur =
        Hashtbl.find_opt by_factor r.factor_id |> Option.value ~default:[]
      in
      Hashtbl.replace by_factor r.factor_id (r :: cur))
    vrows;
  let chosen_rows =
    Hashtbl.fold
      (fun _ rs acc ->
        let sv = preferred_spec_version ~spec_version rs in
        let rs =
          List.filter
            (fun (r : factor_row) -> String.equal r.spec_version sv)
            rs
        in
        List.rev_append rs acc)
      by_factor []
  in
  let meta_map =
    Hashtbl.fold
      (fun sid _ acc -> (sid, meta_of_series_id sid) :: acc)
      by_factor []
  in
  let meta_by_id = List.to_seq meta_map |> Hashtbl.of_seq in
  let rows =
    List.map
      (fun (r : factor_row) ->
        let meta = Hashtbl.find meta_by_id r.factor_id in
        let value =
          match r.level with
          | Some v when Float.is_finite v -> v
          | Some _ ->
              err
                "config.stress_macro: non-finite macro panel level for %s on \
                 %s (%s)"
                r.factor_id
                (Calendar.to_string r.date)
                r.data_vintage
          | None ->
              err
                "config.stress_macro: missing macro panel level for %s on %s \
                 (%s)"
                r.factor_id
                (Calendar.to_string r.date)
                r.data_vintage
        in
        {
          Stress_panel.date = r.date;
          series_id = r.factor_id;
          value;
          currency = meta.Stress_panel.currency;
          unit = meta.Stress_panel.unit;
        })
      chosen_rows
  in
  let meta =
    List.map (fun (_, m) -> m) meta_map
    |> List.sort
         (fun (a : Stress_panel.series_meta) (b : Stress_panel.series_meta) ->
           String.compare a.series_id b.series_id)
  in
  Stress_panel.validate
    { Stress_panel.rows; meta; vintage; contract_version = 1 }

let wrap_error exn =
  let msg = Printexc.to_string exn in
  if contains msg "config.stress_macro" then exn
  else Macro_error ("config.stress_macro: " ^ msg)

let fit_panel (panel : Stress_panel.panel) (inputs : Run.engine_inputs)
    (config : Config.run_config) : Run.macro_stress option =
  if config.Config.stress_macro = [] then None
  else
    try
      let state = Market.market_state inputs.Run.bundle inputs.Run.as_of in
      let book =
        Pricing.build_book inputs.Run.holdings inputs.Run.instruments state
          inputs.Run.base_currency None
      in
      let fit =
        Macro_fit.fit_from_panel_defaults panel inputs.Run.bundle book
          ~base_currency:inputs.Run.base_currency
      in
      Some (Macro_fit.to_run_macro fit)
    with exn -> raise (wrap_error exn)

let panel_and_config_fit (panel : Stress_panel.panel)
    (inputs : Run.engine_inputs) (config : Config.run_config) =
  fit_panel panel inputs config

type panel_source = as_of:Calendar.date -> Stress_panel.panel Lwt.t
(** A Lwt panel source: [as_of] -> materialised macro panel. *)

type macro_loader =
  Run.engine_inputs -> Config.run_config -> Run.macro_stress option Lwt.t

(** Reusable service hook: for runs with [config.stress_macro] non-empty, load
    the panel for [inputs.as_of] and fit the macro model off the main event
    loop. Runs without macro scenarios never touch the source. *)
let of_panel_source (source : panel_source) : macro_loader =
 fun inputs config ->
  if config.Config.stress_macro = [] then Lwt.return_none
  else
    let open Lwt.Infix in
    Lwt.catch
      (fun () ->
        source ~as_of:inputs.Run.as_of >>= fun panel ->
        Lwt_preemptive.detach (fun () -> fit_panel panel inputs config) ())
      (fun exn -> Lwt.fail (wrap_error exn))

(** Production loader backed by persisted Postgres factor observations. *)
let of_pg (conn : Pg.t) : macro_loader =
  of_panel_source (fun ~as_of ->
      Stress_pg.load_factor_observations conn
      |> Lwt.map (fun rows -> panel_of_rows ~as_of rows))

(** Loader without a server-side panel source (memory-store default): any
    request carrying macro scenarios fails loudly rather than returning done
    without them. *)
let unavailable : macro_loader =
 fun _inputs config ->
  if config.Config.stress_macro = [] then Lwt.return_none
  else
    Lwt.fail
      (Macro_error
         "config.stress_macro: no macro panel source is configured on this \
          server")

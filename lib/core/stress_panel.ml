(** Stress-testing market panel: the CSV data boundary for macro factor inputs
    (contract v1, see [docs/stress-panel-contract.md] and agreed plan D3).

    Pure loader/validator, like [Marketdata]: a vintage directory holds
    [series_panel.csv], [series_meta.csv] and [manifest.json]. The engine
    consumes the materialised {!panel}; calendar alignment (intersection vs
    union+ffill) is applied by {!aligned} per factor-spec policy, never by
    silently patching gaps here. Structural violations (duplicate rows, unknown
    series, non-finite values, currency/unit mismatch vs meta, unsupported
    contract version) are loud {!Panel_error}s. *)

exception Panel_error of string

let err fmt = Printf.ksprintf (fun s -> raise (Panel_error s)) fmt

type calendar_policy = Intersection | Union_ffill

type series_meta = {
  series_id : string;
  name : string;
  family : string;
  currency : string;
  unit : string;
  freq : string;
  adjustment : string;
  source : string;
  quote_convention : string;
}

type row = {
  date : Calendar.date;
  series_id : string;
  value : float;
  currency : string;
  unit : string;
}

type panel = {
  rows : row list;  (** sorted by (date, series_id) *)
  meta : series_meta list;
  vintage : string;
  contract_version : int;
}

let find_meta (p : panel) id =
  match
    List.find_opt (fun (m : series_meta) -> String.equal m.series_id id) p.meta
  with
  | Some m -> m
  | None -> err "stress_panel: unknown series_id %s (not in series_meta)" id

let series_ids (p : panel) =
  List.map (fun (m : series_meta) -> m.series_id) p.meta
  |> List.sort_uniq String.compare

let parse_float s =
  let v =
    try float_of_string s
    with Failure _ -> err "stress_panel: bad numeric value %S" s
  in
  if Float.is_finite v then v else err "stress_panel: non-finite value %S" s

let data_rows csv =
  let rows = Csv.check_width (Csv.parse_string csv) in
  match rows with
  | [] -> err "stress_panel: empty csv"
  | hdr :: body -> (Csv.header_index (hdr :: []), body)

let meta_of_csv csv =
  let idx, body = data_rows csv in
  let get r k = Csv.col idx k r in
  let meta : series_meta list =
    List.map
      (fun r ->
        {
          series_id = get r "series_id";
          name = get r "name";
          family = get r "family";
          currency = get r "currency";
          unit = get r "unit";
          freq = get r "freq";
          adjustment = get r "adjustment";
          source = get r "source";
          quote_convention = get r "quote_convention";
        })
      body
  in
  let seen = Hashtbl.create 64 in
  List.iter
    (fun (m : series_meta) ->
      if m.series_id = "" then err "stress_panel: empty series_id in meta";
      if Hashtbl.mem seen m.series_id then
        err "stress_panel: duplicate series_id %s in meta" m.series_id;
      Hashtbl.replace seen m.series_id ())
    meta;
  meta

let rows_of_csv csv =
  let idx, body = data_rows csv in
  let get r k = Csv.col idx k r in
  List.map
    (fun r ->
      let ds = get r "date" in
      let date =
        try Calendar.of_string ds
        with Calendar.Invalid_date msg ->
          err "stress_panel: bad date %S (%s)" ds msg
      in
      {
        date;
        series_id = get r "series_id";
        value = parse_float (get r "value");
        currency = get r "currency";
        unit = get r "unit";
      })
    body

open Yojson.Basic.Util

let manifest_of_json s =
  let j = Yojson.Basic.from_string s in
  let version = j |> member "contract_version" |> to_int in
  let vintage = j |> member "vintage" |> to_string in
  if version <> 1 then
    err "stress_panel: unsupported contract_version %d (expected 1)" version;
  (version, vintage)

let validate p =
  let meta_by_id =
    List.map (fun (m : series_meta) -> (m.series_id, m)) p.meta
    |> List.to_seq |> Hashtbl.of_seq
  in
  let seen = Hashtbl.create 1024 in
  List.iter
    (fun r ->
      let m =
        match Hashtbl.find_opt meta_by_id r.series_id with
        | Some m -> m
        | None ->
            err "stress_panel: row for unknown series_id %s (not in meta)"
              r.series_id
      in
      let key = (Calendar.to_ordinal r.date, r.series_id) in
      if Hashtbl.mem seen key then
        err "stress_panel: duplicate row (%s, %s)"
          (Calendar.to_string r.date)
          r.series_id;
      Hashtbl.replace seen key ();
      if r.currency <> m.currency then
        err "stress_panel: %s on %s currency %S != meta %S" r.series_id
          (Calendar.to_string r.date)
          r.currency m.currency;
      if r.unit <> m.unit then
        err "stress_panel: %s on %s unit %S != meta %S" r.series_id
          (Calendar.to_string r.date)
          r.unit m.unit)
    p.rows;
  if p.rows = [] then err "stress_panel: panel has no rows";
  {
    p with
    rows =
      List.sort
        (fun a b ->
          match Calendar.compare a.date b.date with
          | 0 -> String.compare a.series_id b.series_id
          | c -> c)
        p.rows;
  }

let of_csv_strings ~panel_csv ~meta_csv ~manifest_json =
  let version, vintage = manifest_of_json manifest_json in
  validate
    {
      rows = rows_of_csv panel_csv;
      meta = meta_of_csv meta_csv;
      vintage;
      contract_version = version;
    }

let read_file path =
  try
    let ic = open_in_bin path in
    let n = in_channel_length ic in
    let s = really_input_string ic n in
    close_in ic;
    s
  with Sys_error msg -> err "stress_panel: %s" msg

let load_dir dir =
  let join f = Filename.concat dir f in
  if not (Sys.file_exists (join "series_panel.csv")) then
    err "stress_panel: %s/series_panel.csv not found" dir;
  (* Csv.parse_file keeps ""-quoted newlines intact; read via files so the
     in-memory string path and the on-disk path share one parser. *)
  let panel_csv = read_file (join "series_panel.csv") in
  let meta_csv = read_file (join "series_meta.csv") in
  let manifest_json = read_file (join "manifest.json") in
  of_csv_strings ~panel_csv ~meta_csv ~manifest_json

(** [(date, value)] observations of one series, ascending. *)
let series p id =
  ignore (find_meta p id);
  List.filter_map
    (fun r ->
      if String.equal r.series_id id then Some (r.date, r.value) else None)
    p.rows

(** Pivot [ids] onto a shared date axis. [Intersection]: only dates present in
    every series. [Union_ffill]: union of dates, last observation carried
    forward; a series with no observation on/before a union date is a loud error
    (leading gaps are never back-filled). Matrix shape (n_dates, |ids|). *)
let aligned p ids ~policy =
  let per_series =
    List.map
      (fun id ->
        match series p id with
        | [] -> err "stress_panel: series %s has no observations" id
        | obs -> (id, obs))
      ids
  in
  let lookup = Hashtbl.create 1024 in
  List.iter
    (fun (id, obs) ->
      List.iter
        (fun (d, v) -> Hashtbl.replace lookup (id, Calendar.to_ordinal d) v)
        obs)
    per_series;
  let get id d = Hashtbl.find_opt lookup (id, Calendar.to_ordinal d) in
  let dates =
    match policy with
    | Intersection ->
        let first = snd (List.hd per_series) in
        List.filter_map
          (fun (d, _) ->
            if
              List.for_all (fun (id, _) -> Option.is_some (get id d)) per_series
            then Some d
            else None)
          first
    | Union_ffill ->
        per_series
        |> List.concat_map (fun (_, obs) -> List.map fst obs)
        |> List.sort_uniq Calendar.compare
  in
  if dates = [] then
    err "stress_panel: aligned(%s) produced no dates" (String.concat "," ids);
  let last = Array.make (List.length per_series) Float.nan in
  let mat =
    Array.of_list
      (List.map
         (fun d ->
           Array.of_list
             (List.mapi
                (fun j (id, _) ->
                  match policy with
                  | Intersection -> Option.get (get id d)
                  | Union_ffill -> (
                      match get id d with
                      | Some v ->
                          last.(j) <- v;
                          v
                      | None ->
                          if Float.is_nan last.(j) then
                            err
                              "stress_panel: series %s has no observation \
                               on/before %s (union_ffill cannot back-fill)"
                              id (Calendar.to_string d)
                          else last.(j)))
                per_series))
         dates)
  in
  (Array.of_list dates, mat)

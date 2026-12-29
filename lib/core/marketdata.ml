(** Market-data snapshot contract (ADR-006). Port of [core/marketdata.py].

    Divergence (greenfield, agreed): the Python bundle is four Parquet files + a
    sha-pinned manifest. There is no mature OCaml Parquet library, so the OCaml
    bundle is an in-memory record loaded from the JSON/CSV fixtures written by
    [python/export_fixtures.py]. Money-like values (closes, FX) stay exact
    {!Money.t} at the boundary (invariant §3.7); model parameters (zero rates,
    vols) are float64. *)

(** Q14 tenor grid; linear interpolation on zero rates inside, flat outside. *)
let tenors =
  [
    ("1M", 1. /. 12.);
    ("3M", 0.25);
    ("6M", 0.5);
    ("1Y", 1.);
    ("2Y", 2.);
    ("3Y", 3.);
    ("5Y", 5.);
    ("7Y", 7.);
    ("10Y", 10.);
    ("15Y", 15.);
    ("20Y", 20.);
    ("30Y", 30.);
  ]

let base_currency = "EUR"

type price_row = {
  instrument_id : string;
  date : Calendar.date;
  close : Money.t;
  currency : string;
}

type fx_row = { date : Calendar.date; currency : string; rate_to_eur : Money.t }

type curve_row = {
  date : Calendar.date;
  curve_id : string;
      (** e.g. GOV:DE:EUR, GOV:EA:EUR, GOV:EA_AAA:EUR, GOV:US:USD,
          ISSUER:<issuer>:<ccy>, RATING:<rating>:<ccy>, SWAP:EUR
          (resolved by curve policy CP1; true identities only). Bare ISO
          currency keys are normalised to SWAP:<ccy> once at bundle load. *)
  tenor : string;
  tenor_years : float;
  zero_rate : float;
}

(** Normalise a bare ISO currency curve key to [SWAP:<ccy>] once at bundle
    load. True curve identities (anything containing [':'], e.g. [GOV:EA:EUR]
    and [GOV:EA_AAA:EUR]) are never rewritten or aliased. *)
let normalise_curve_id curve_id =
  if String.contains curve_id ':' then curve_id
  else if Currencies.is_iso_currency (Some curve_id) then "SWAP:" ^ curve_id
  else curve_id

(** Raised by {!check_curve_grid} when a dated curve group violates the Q14
    contract. Callers map it to their own error type ([Invalid_argument] in
    [Risk_db.Db], [Market.Market_data_error] in the engine). *)
exception Curve_grid_error of string

(** Every [date × curve_id] group in the history must carry the full Q14 tenor
    grid, in Q14 order, with matching [tenor_years] (absolute tolerance 1e-9),
    finite tenor years and finite zero rates. Row order is the input-list order
    within each group (groups may be interleaved across dates/curves). Raises
    {!Curve_grid_error} naming the first offending curve id and date. *)
let check_curve_grid (curves : curve_row list) =
  if curves = [] then raise (Curve_grid_error "curve grid is empty");
  let expected_labels = List.map fst tenors in
  let expected = tenors in
  let groups = Hashtbl.create 16 in
  List.iter
    (fun (r : curve_row) ->
      let k = (Calendar.to_string r.date, r.curve_id) in
      let rows =
        match Hashtbl.find_opt groups k with Some l -> l | None -> []
      in
      Hashtbl.replace groups k (r :: rows))
    curves;
  let keys =
    Hashtbl.fold (fun k _ acc -> k :: acc) groups []
    |> List.sort (fun (d1, c1) (d2, c2) ->
           let c = String.compare c1 c2 in
           if c <> 0 then c else String.compare d1 d2)
  in
  List.iter
    (fun ((ds, cid) as k) ->
      let rows = List.rev (Hashtbl.find groups k) in
      (* Non-finite values can poison pricing/factor history; NaN/inf are
         never a valid rate or position on the tenor grid. Negative zero
         rates are legitimate and intentionally accepted. *)
      List.iter
        (fun (r : curve_row) ->
          if not (Float.is_finite r.tenor_years) then
            raise
              (Curve_grid_error
                 (Printf.sprintf
                    "curve grid for %s on %s: non-finite tenor_years for \
                     tenor %s"
                    cid ds r.tenor));
          if not (Float.is_finite r.zero_rate) then
            raise
              (Curve_grid_error
                 (Printf.sprintf
                    "curve grid for %s on %s: non-finite zero_rate for tenor \
                     %s"
                    cid ds r.tenor)))
        rows;
      let seen = Hashtbl.create 16 in
      List.iter
        (fun (r : curve_row) ->
          if Hashtbl.mem seen r.tenor then
            raise
              (Curve_grid_error
                 (Printf.sprintf
                    "curve grid for %s on %s: duplicate tenor %s" cid ds
                    r.tenor));
          Hashtbl.replace seen r.tenor ())
        rows;
      let names = List.map (fun (r : curve_row) -> r.tenor) rows in
      if names <> expected_labels then (
        let sorted_names = List.sort String.compare names in
        let sorted_expected = List.sort String.compare expected_labels in
        let msg =
          if sorted_names = sorted_expected then
            Printf.sprintf
              "curve grid for %s on %s has tenors [%s] out of order, expected \
               Q14 order [%s]"
              cid ds
              (String.concat "," names)
              (String.concat "," expected_labels)
          else
            Printf.sprintf
              "curve grid for %s on %s has tenor labels [%s], expected Q14 \
               [%s]"
              cid ds
              (String.concat "," names)
              (String.concat "," expected_labels)
        in
        raise (Curve_grid_error msg));
      List.iter2
        (fun (r : curve_row) (label, ty) ->
          if abs_float (r.tenor_years -. ty) > 1e-9 then
            raise
              (Curve_grid_error
                 (Printf.sprintf
                    "curve grid for %s on %s: tenor %s has tenor_years %.17g, \
                     expected %.17g (Q14)"
                    cid ds label r.tenor_years ty)))
        rows expected)
    keys

type vol_row = { instrument_id : string; atm_vol_30d : float }
type spread_row = { instrument_id : string; spread : float }
type dividend_row = { instrument_id : string; dividend_yield : float }

type bundle = {
  prices : price_row list;
  fx : fx_row list;
  curves : curve_row list;
  vols : vol_row list;
  spreads : spread_row list;
  dividends : dividend_row list;
}

(** [(currency, rate_to_eur)] on one date. EUR itself is not synthesised —
    callers add it, matching the Python [fx_rates] behaviour. *)
let fx_rates (b : bundle) on =
  List.filter_map
    (fun (r : fx_row) ->
      if Calendar.equal r.date on then Some (r.currency, r.rate_to_eur)
      else None)
    b.fx

(* --- JSON fixture bridge (schema: fixtures/mini-v1, see python/README.md) --- *)

open Yojson.Basic.Util

let money_of_json j = Money.decimal_of_string (to_string j)
let date_of_json j = Calendar.of_string (to_string j)

let price_row_of_yojson j =
  {
    instrument_id = j |> member "instrument_id" |> to_string;
    date = j |> member "date" |> date_of_json;
    close = j |> member "close" |> money_of_json;
    currency = j |> member "currency" |> to_string;
  }

let fx_row_of_yojson j =
  {
    date = j |> member "date" |> date_of_json;
    currency = j |> member "currency" |> to_string;
    rate_to_eur = j |> member "rate_to_eur" |> money_of_json;
  }

let curve_row_of_yojson j =
  (* New schema uses [curve_id]; legacy fixtures used [currency] as the key.
     Accept both so old bundles still load (curve_id = currency fallback). *)
  let curve_id =
    match j |> member "curve_id" with
    | `Null -> (
        match j |> member "currency" with
        | `Null -> raise (Yojson.Basic.Util.Type_error ("missing curve_id", j))
        | c -> to_string c)
    | c -> to_string c
  in
  {
    date = j |> member "date" |> date_of_json;
    curve_id = normalise_curve_id curve_id;
    tenor = j |> member "tenor" |> to_string;
    tenor_years = j |> member "tenor_years" |> to_number;
    zero_rate = j |> member "zero_rate" |> to_number;
  }

let vol_row_of_yojson j =
  {
    instrument_id = j |> member "instrument_id" |> to_string;
    atm_vol_30d = j |> member "atm_vol_30d" |> to_number;
  }

let spread_row_of_yojson j =
  {
    instrument_id = j |> member "instrument_id" |> to_string;
    spread = j |> member "spread" |> to_number;
  }

let dividend_row_of_yojson j =
  {
    instrument_id = j |> member "instrument_id" |> to_string;
    dividend_yield = j |> member "dividend_yield" |> to_number;
  }

let bundle_of_yojson j =
  {
    prices = j |> member "prices" |> to_list |> List.map price_row_of_yojson;
    fx = j |> member "fx" |> to_list |> List.map fx_row_of_yojson;
    curves = j |> member "curves" |> to_list |> List.map curve_row_of_yojson;
    vols = j |> member "vols" |> to_list |> List.map vol_row_of_yojson;
    spreads = j |> member "spreads" |> to_list |> List.map spread_row_of_yojson;
    dividends =
      j |> member "dividends" |> to_list |> List.map dividend_row_of_yojson;
  }

let bundle_of_file path = bundle_of_yojson (Yojson.Basic.from_file path)

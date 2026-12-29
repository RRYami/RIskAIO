(** Live Postgres/TimescaleDB reader for the market-data [v_*] contract
    ([db/schema.sql]). Selects every contract view through Caqti and hands the
    rows to {!Risk_db.Db.bundle_of_tuples}; the engine stays pure and the DB
    layer keeps no driver. Money columns stay decimal text all the way to
    {!Risk_core.Money.decimal_of_string}. *)

open Lwt.Infix
open Caqti_request.Infix

let fail_wrap f =
  Lwt.bind f (function
    | Ok v -> Lwt.return v
    | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))

let prices_req =
  Caqti_type.(string ->* t4 string string string string)
    "SELECT instrument_id, date, close, currency FROM v_prices WHERE \
     date::date <= ?::date ORDER BY instrument_id, date"

let fx_req =
  Caqti_type.(string ->* t3 string string string)
    "SELECT date, currency, rate_to_eur FROM v_fx WHERE date::date <= ?::date \
     ORDER BY currency, date"

let curves_req =
  Caqti_type.(string ->* t5 string string string float float)
    "SELECT date, curve_id, tenor, tenor_years, zero_rate FROM v_curves WHERE \
     date::date <= ?::date ORDER BY curve_id, date, tenor_years"

(* Vols, spreads and dividends are currently undated as-of snapshots (see
   db/schema.sql); only dated prices, FX and curves honor the [as_of] cutoff. *)
let vols_req =
  Caqti_type.(unit ->* t2 string float)
    "SELECT instrument_id, atm_vol_30d FROM v_vols ORDER BY instrument_id"

let spreads_req =
  Caqti_type.(unit ->* t2 string float)
    "SELECT instrument_id, spread FROM v_spreads ORDER BY instrument_id"

let dividends_req =
  Caqti_type.(unit ->* t2 string float)
    "SELECT instrument_id, dividend_yield FROM v_dividends ORDER BY \
     instrument_id"

let cutoff_string = function
  | Some d -> Risk_core.Calendar.to_string d
  | None -> "9999-12-31"

(** Load the market-data bundle. With [~as_of], dated prices, FX rates and
    curves after that date are excluded; vols, spreads and dividends are undated
    snapshots and are always included as currently stored. *)
let load_bundle ?as_of (conn : Pg.t) =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      let cutoff = cutoff_string as_of in
      fail_wrap (C.collect_list prices_req cutoff) >>= fun prices_rows ->
      fail_wrap (C.collect_list fx_req cutoff) >>= fun fx_rows ->
      fail_wrap (C.collect_list curves_req cutoff) >>= fun curves_rows ->
      fail_wrap (C.collect_list vols_req ()) >>= fun vols_rows ->
      fail_wrap (C.collect_list spreads_req ()) >>= fun spreads_rows ->
      fail_wrap (C.collect_list dividends_req ()) >>= fun dividend_rows ->
      let prices =
        List.map
          (fun (instrument_id, date, close, currency) ->
            Risk_db.Db.{ instrument_id; date; close; currency })
          prices_rows
      in
      let fx =
        List.map
          (fun (date, currency, rate_to_eur) ->
            Risk_db.Db.{ date; currency; rate_to_eur })
          fx_rows
      in
      let curves =
        List.map
          (fun (date, curve_id, tenor, tenor_years, zero_rate) ->
            Risk_db.Db.{ date; curve_id; tenor; tenor_years; zero_rate })
          curves_rows
      in
      let vols =
        List.map
          (fun (instrument_id, atm_vol_30d) ->
            Risk_db.Db.{ instrument_id; atm_vol_30d })
          vols_rows
      in
      let spreads =
        List.map
          (fun (instrument_id, spread) -> Risk_db.Db.{ instrument_id; spread })
          spreads_rows
      in
      let dividends =
        List.map
          (fun (instrument_id, dividend_yield) ->
            Risk_db.Db.{ instrument_id; dividend_yield })
          dividend_rows
      in
      Lwt.return
        (Risk_db.Db.bundle_of_tuples ~prices ~fx ~curves ~vols ~spreads
           ~dividends))

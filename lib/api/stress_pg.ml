(** Live Postgres reader for the DB stress scenario library
    ([stress_scenario_def] + [stress_scenario_shock], [db/stress.sql]). Selects
    the rows through Caqti and hands them to the pure
    {!Risk_engine.Stress.scenario_of_rows}; status/version filtering and unit
    normalisation stay in the engine. *)

open Lwt.Infix
open Caqti_request.Infix
open Risk_engine

let fail_wrap f =
  Lwt.bind f (function
    | Ok v -> Lwt.return v
    | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))

let scenario_defs_req =
  Caqti_type.(unit ->* t7 string int string string string int string)
    "SELECT scenario_id, version, label, narrative, kind, horizon_days, status \
     FROM stress_scenario_def ORDER BY scenario_id, version"

let scenario_shocks_req =
  Caqti_type.(unit ->* t6 string int string string float string)
    "SELECT scenario_id, version, factor_id, factor_spec_version, shock_value, \
     unit FROM stress_scenario_shock ORDER BY scenario_id, version, factor_id"

let load_scenario_rows (conn : Pg.t) =
  let module C = (val conn : Caqti_lwt.CONNECTION) in
  fail_wrap (C.collect_list scenario_defs_req ()) >>= fun def_rows ->
  fail_wrap (C.collect_list scenario_shocks_req ()) >>= fun shock_rows ->
  let defs =
    List.map
      (fun (scenario_id, version, label, narrative, kind, horizon_days, status)
         ->
        Stress.
          { scenario_id; version; label; narrative; kind; horizon_days; status })
      def_rows
  in
  let shocks =
    List.map
      (fun ( scenario_id,
             version,
             factor_id,
             factor_spec_version,
             shock_value,
             unit ) ->
        Stress.
          {
            scenario_id;
            version;
            factor_id;
            factor_spec_version;
            shock_value;
            unit;
          })
      shock_rows
  in
  Lwt.return (defs, shocks)

let load_scenarios ?(specs = []) ?(include_drafts = false) (conn : Pg.t) =
  load_scenario_rows conn >>= fun (defs, shocks) ->
  Lwt.return (Stress.scenario_of_rows ~specs ~include_drafts defs shocks)

(** Live Postgres readers for stress data ([db/stress.sql]):
    - the DB stress scenario library ([stress_scenario_def] +
      [stress_scenario_shock]): selects rows through Caqti and hands them to the
      pure {!Risk_engine.Stress.scenario_of_rows}; status/version filtering and
      unit normalisation stay in the engine;
    - persisted macro factor observations ([v_factor_observations]): RIS-26
      selects rows through Caqti and lets {!Macro_loader} pick a vintage
      available at [as_of] and materialise a {!Risk_core.Stress_panel.panel}. *)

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
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.collect_list scenario_defs_req ()) >>= fun def_rows ->
      fail_wrap (C.collect_list scenario_shocks_req ()) >>= fun shock_rows ->
      let defs =
        List.map
          (fun ( scenario_id,
                 version,
                 label,
                 narrative,
                 kind,
                 horizon_days,
                 status ) ->
            Stress.
              {
                scenario_id;
                version;
                label;
                narrative;
                kind;
                horizon_days;
                status;
              })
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
      Lwt.return (defs, shocks))

let load_scenarios ?(specs = []) ?(include_drafts = false) (conn : Pg.t) =
  load_scenario_rows conn >>= fun (defs, shocks) ->
  Lwt.return (Stress.scenario_of_rows ~specs ~include_drafts defs shocks)

type factor_observation = {
  factor_id : string;
  spec_version : string;
  data_vintage : string;
  date : Risk_core.Calendar.date;
  level : float option;
  ret : float option;
}
(** Persisted factor-observation row ([v_factor_observations]). [level] is the
    raw panel series level used by the macro panel loader; [ret] is retained for
    completeness / future prebuilt-return sources. *)

let factor_observations_req =
  Caqti_type.(
    string ->* t6 string string string string (option float) (option float))
    "SELECT factor_id, spec_version, data_vintage, date::text, level, ret FROM \
     v_factor_observations WHERE date <= ?::date ORDER BY data_vintage, date, \
     factor_id"

(** Persisted factor observations visible on or before [as_of] (all rows when
    omitted). Vintage/as-of selection is pure and lives in
    {!Macro_loader.panel_of_rows}. *)
let load_factor_observations ?as_of (conn : Pg.t) =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      let cutoff =
        match as_of with
        | Some d -> Risk_core.Calendar.to_string d
        | None -> "9999-12-31"
      in
      fail_wrap (C.collect_list factor_observations_req cutoff)
      |> Lwt.map (fun rows ->
             List.map
               (fun (factor_id, spec_version, data_vintage, date_s, level, ret)
                  ->
                 let date =
                   try Risk_core.Calendar.of_string date_s
                   with Risk_core.Calendar.Invalid_date msg ->
                     failwith
                       (Printf.sprintf
                          "stress_pg: invalid factor_observations date %S (%s)"
                          date_s msg)
                 in
                 { factor_id; spec_version; data_vintage; date; level; ret })
               rows))

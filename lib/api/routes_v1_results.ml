(** RIS-29 read routes: entity/portfolio discovery and persisted run results.

    All result routes read only the persisted [`Job.payload`] document from the
    configured store; they never invoke the engine. The run summary is returned
    for every status; derived result reads (`/var`, `/component-var`,
    `/exposures`, `/stress`, `/pnl`) return `409` with `code = "run_<status>"`
    until the run is done. Unknown runs and cross-entity reads return `404`. *)

open Risk_core
open Risk_engine
open Lwt.Infix
open Caqti_request.Infix

let json_response ?(status = `OK) j =
  let headers = Cohttp.Header.init_with "content-type" "application/json" in
  Cohttp_lwt_unix.Server.respond_string ~headers ~status
    ~body:(Yojson.Basic.to_string j) ()

let field_error field message = Errors.validation ~field message

let unavailable message =
  Errors.make ~status:`Service_unavailable ~code:"unavailable" ~field:"" message

let fail_wrap f =
  Lwt.bind f (function
    | Ok v -> Lwt.return v
    | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))

type row = {
  view : string;
  dimension : string option;
  key : string option;
  measure : string;
  slice : (string * Yojson.Basic.t) list;
  value : float;
  value_currency : string option;
}

let float_of_json = function
  | `Float f -> f
  | `Int i -> float_of_int i
  | `String s -> (
      try float_of_string s
      with Failure _ -> invalid_arg ("expected number, got " ^ s))
  | _ -> invalid_arg "expected number"

let int_of_json = function
  | `Int i -> i
  | `Float f when Float.is_integer f -> int_of_float f
  | `String s -> ( try int_of_string s with Failure _ -> invalid_arg s)
  | _ -> invalid_arg "expected integer"

let opt_string_of_json = function
  | `Null -> None
  | `String s -> Some s
  | _ -> invalid_arg "expected string or null"

let row_of_json j =
  let member key =
    match j with
    | `Assoc fields -> (
        match List.assoc_opt key fields with
        | Some v -> v
        | None -> invalid_arg ("persisted row missing " ^ key))
    | _ -> invalid_arg "persisted row is not an object"
  in
  let view =
    match member "view" with `String s -> s | _ -> invalid_arg "row.view"
  in
  let dimension = opt_string_of_json (member "dimension") in
  let key = opt_string_of_json (member "key") in
  let measure =
    match member "measure" with
    | `String s -> s
    | _ -> invalid_arg "row.measure"
  in
  let slice =
    match member "slice" with
    | `Assoc fields -> fields
    | _ -> invalid_arg "row.slice"
  in
  let value = float_of_json (member "value") in
  let value_currency = opt_string_of_json (member "value_currency") in
  { view; dimension; key; measure; slice; value; value_currency }

let persisted_rows (job : Job.t) = List.map row_of_json job.Job.rows
let slice_field (r : row) key = List.assoc_opt key r.slice

let slice_float_opt r key =
  match slice_field r key with None -> None | Some v -> Some (float_of_json v)

let slice_int_opt r key =
  match slice_field r key with None -> None | Some v -> Some (int_of_json v)

let slice_string_opt r key =
  match slice_field r key with
  | None | Some `Null -> None
  | Some (`String s) -> Some s
  | Some _ -> None

let entity_of_request req =
  match Uri.get_query_param (Cohttp.Request.uri req) "entity_id" with
  | None -> Ok None
  | Some s ->
      let s = String.trim s in
      if s = "" then
        Error (field_error "entity_id" "entity_id must not be empty")
      else Ok (Some s)

let query_filter req key =
  match Uri.get_query_param (Cohttp.Request.uri req) key with
  | None -> None
  | Some s ->
      let s = String.trim s in
      if s = "" then Some `Empty else Some (`Value s)

(* --- discovery queries --- *)

let entities_req =
  Caqti_type.(unit ->* t2 string string)
    "SELECT id, name FROM entities ORDER BY name, id"

let entity_exists_req =
  Caqti_type.(string ->? string) "SELECT id FROM entities WHERE id = ?"

let portfolios_req =
  Caqti_type.(string ->* t6 string string string string string int)
    "SELECT p.id, p.entity_id, p.name, p.strategy, p.base_currency, \
     COALESCE((SELECT count(*)::int FROM portfolio_positions pp WHERE \
     pp.entity_id = p.entity_id AND pp.portfolio_id = p.id AND pp.as_of = \
     (SELECT max(pp2.as_of) FROM portfolio_positions pp2 WHERE pp2.entity_id = \
     p.entity_id AND pp2.portfolio_id = p.id)), 0) FROM portfolios p WHERE \
     p.entity_id = ? AND p.archived_at IS NULL ORDER BY p.name, p.id"

let portfolio_req =
  Caqti_type.(
    string
    ->? t12 string string string string string string string float string
          (option string) string int)
    "SELECT id, entity_id, name, strategy, base_currency, domicile, \
     var_horizons::text, confidence, horizon_method, var_limit::text, \
     run_config::text, version FROM portfolios WHERE id = ?"

let share_classes_req =
  Caqti_type.(t2 string string ->* t6 string string string string string bool)
    "SELECT id, code, name, currency, distribution_policy, hedged FROM \
     share_classes WHERE entity_id = ? AND portfolio_id = ? ORDER BY code, id"

let positions_req =
  Caqti_type.(
    t4 string string string string
    ->* t10 string string (option string) string string string string
          (option string) string string)
    "WITH snapshot AS (SELECT max(as_of) AS d FROM portfolio_positions WHERE \
     entity_id = ? AND portfolio_id = ?) SELECT p.id, p.as_of::text, \
     p.share_class_id, p.instrument_id, p.quantity::text, \
     p.market_value_local::text, p.currency, p.price::text, p.raw_identifier, \
     p.raw_identifier_type FROM portfolio_positions p JOIN snapshot s ON \
     p.as_of = s.d WHERE p.entity_id = ? AND p.portfolio_id = ? ORDER BY \
     p.instrument_id, p.share_class_id NULLS FIRST, p.id"

let q_entities conn =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.collect_list entities_req ()))

let q_entity_exists conn id =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.find_opt entity_exists_req id) >|= function
      | Some _ -> true
      | None -> false)

let q_portfolios conn entity_id =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.collect_list portfolios_req entity_id))

let q_portfolio conn portfolio_id =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.find_opt portfolio_req portfolio_id))

let q_share_classes conn ~entity_id ~portfolio_id =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.collect_list share_classes_req (entity_id, portfolio_id)))

let q_positions conn ~entity_id ~portfolio_id =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap
        (C.collect_list positions_req
           (entity_id, portfolio_id, entity_id, portfolio_id)))

let handle_entities svc =
  match Service.pg_conn svc with
  | None ->
      Errors.respond
        (unavailable
           "entity discovery requires Postgres mode; start the API with \
            --db-url")
  | Some conn ->
      q_entities conn >>= fun rows ->
      let items =
        List.map
          (fun (id, name) ->
            `Assoc [ ("id", `String id); ("name", `String name) ])
          rows
      in
      json_response (`Assoc [ ("items", `List items) ])

let handle_entity_portfolios svc entity_id =
  match Service.pg_conn svc with
  | None ->
      Errors.respond
        (unavailable
           "entity discovery requires Postgres mode; start the API with \
            --db-url")
  | Some conn ->
      q_entity_exists conn entity_id >>= fun exists ->
      if not exists then
        Errors.respond
          (Errors.not_found ~field:"entity_id" ("no such entity: " ^ entity_id))
      else
        q_portfolios conn entity_id >>= fun rows ->
        let items =
          List.map
            (fun (id, entity_id, name, strategy, base_currency, positions_count)
               ->
              `Assoc
                [
                  ("id", `String id);
                  ("entity_id", `String entity_id);
                  ("name", `String name);
                  ("strategy", `String strategy);
                  ("base_currency", `String base_currency);
                  ("positions_count", `Int positions_count);
                ])
            rows
        in
        json_response (`Assoc [ ("items", `List items) ])

let handle_portfolio svc portfolio_id req =
  match Service.pg_conn svc with
  | None ->
      Errors.respond
        (unavailable
           "portfolio discovery requires Postgres mode; start the API with \
            --db-url")
  | Some conn -> (
      q_portfolio conn portfolio_id >>= function
      | None ->
          Errors.respond
            (Errors.not_found ~field:"id"
               ("no such portfolio: " ^ portfolio_id))
      | Some
          ( id,
            entity_id,
            name,
            strategy,
            base_currency,
            domicile,
            var_horizons_s,
            confidence,
            horizon_method,
            var_limit_s,
            run_config_s,
            version ) -> (
          match entity_of_request req with
          | Error e -> Errors.respond e
          | Ok requested_entity ->
              let entity_matches =
                match requested_entity with
                | None -> true
                | Some expected -> String.equal expected entity_id
              in
              if not entity_matches then
                Errors.respond
                  (Errors.not_found ~field:"id"
                     ("no such portfolio: " ^ portfolio_id))
              else
                q_share_classes conn ~entity_id ~portfolio_id
                >>= fun share_classes ->
                q_positions conn ~entity_id ~portfolio_id >>= fun positions ->
                let share_classes_json =
                  List.map
                    (fun (id, code, name, currency, distribution_policy, hedged)
                       ->
                      `Assoc
                        [
                          ("id", `String id);
                          ("code", `String code);
                          ("name", `String name);
                          ("currency", `String currency);
                          ("distribution_policy", `String distribution_policy);
                          ("hedged", `Bool hedged);
                        ])
                    share_classes
                in
                let positions_json =
                  List.map
                    (fun ( id,
                           as_of,
                           share_class_id,
                           instrument_id,
                           quantity,
                           market_value_local,
                           currency,
                           price,
                           raw_identifier,
                           raw_identifier_type ) ->
                      `Assoc
                        [
                          ("id", `String id);
                          ("as_of", `String as_of);
                          ( "share_class_id",
                            match share_class_id with
                            | None -> `Null
                            | Some s -> `String s );
                          ("instrument_id", `String instrument_id);
                          ("quantity", `String quantity);
                          ("market_value_local", `String market_value_local);
                          ("currency", `String currency);
                          ( "price",
                            match price with
                            | None -> `Null
                            | Some s -> `String s );
                          ("raw_identifier", `String raw_identifier);
                          ("raw_identifier_type", `String raw_identifier_type);
                        ])
                    positions
                in
                let var_limit =
                  match var_limit_s with
                  | None -> `Null
                  | Some s -> Yojson.Basic.from_string s
                in
                json_response
                  (`Assoc
                     [
                       ("id", `String id);
                       ("entity_id", `String entity_id);
                       ("name", `String name);
                       ("strategy", `String strategy);
                       ("base_currency", `String base_currency);
                       ("domicile", `String domicile);
                       ("var_horizons", Yojson.Basic.from_string var_horizons_s);
                       ("confidence", `Float confidence);
                       ("horizon_method", `String horizon_method);
                       ("var_limit", var_limit);
                       ("run_config", Yojson.Basic.from_string run_config_s);
                       ("share_classes", `List share_classes_json);
                       ("positions", `List positions_json);
                       ("version", `Int version);
                     ])))

(* --- run result routes --- *)

let load_scoped_run svc id req =
  match entity_of_request req with
  | Error e -> Lwt.return (Error e)
  | Ok requested_entity -> (
      Service.get svc id >|= fun opt ->
      match opt with
      | None -> Error (Errors.not_found ~field:"id" ("no such run: " ^ id))
      | Some job ->
          let matches =
            match requested_entity with
            | None -> true
            | Some expected -> job.Job.entity_id = Some expected
          in
          if not matches then
            Error (Errors.not_found ~field:"id" ("no such run: " ^ id))
          else Ok job)

let require_done job =
  match job.Job.status with
  | Job.Done -> Ok job
  | status ->
      let status_s = Job.string_of_status status in
      let message =
        match status with
        | Job.Failed m ->
            Printf.sprintf "run %s has status %s: %s" job.Job.id status_s m
        | _ ->
            Printf.sprintf
              "run %s has status %s; results are available only when status is \
               done"
              job.Job.id status_s
      in
      Error
        (Errors.make ~status:`Conflict ~code:("run_" ^ status_s) ~field:"id"
           message)

let with_scoped_run svc id req f =
  Lwt.catch
    (fun () ->
      load_scoped_run svc id req >>= function
      | Error e -> Errors.respond e
      | Ok job -> f job)
    (fun exn -> Errors.respond (Errors.internal (Printexc.to_string exn)))

let with_done_run svc id req f =
  with_scoped_run svc id req (fun job ->
      match require_done job with
      | Error e -> Errors.respond e
      | Ok job -> f job)

let run_summary_json (job : Job.t) =
  let error =
    match Job.error_of_status job.Job.status with
    | None -> `Null
    | Some s -> `String s
  in
  `Assoc
    [
      ("id", `String job.Job.id);
      ( "entity_id",
        match job.Job.entity_id with None -> `Null | Some s -> `String s );
      ( "portfolio_id",
        match job.Job.portfolio_id with None -> `Null | Some s -> `String s );
      ("status", `String (Job.string_of_status job.Job.status));
      ("as_of", `String (Calendar.to_string job.Job.as_of));
      ("base_currency", `String job.Job.base_currency);
      ("created", `Float job.Job.created);
      ( "finished",
        match job.Job.finished with None -> `Null | Some f -> `Float f );
      ("error", error);
      ("config", Config.to_yojson job.Job.config);
      ("diagnostics", `Assoc job.Job.diagnostics);
      ("pnl_horizons", `List (List.map (fun (h, _) -> `String h) job.Job.pnl));
    ]

let handle_run svc id req =
  with_scoped_run svc id req (fun job -> json_response (run_summary_json job))

(* Result percentages are fractions of stored NAV, never recomputed. A missing
   or zero NAV cannot be divided by, so the percentage fields are null. *)
let pct_of_nav_json ~nav value =
  match (nav, value) with
  | Some nav, Some v when nav <> 0. -> `Float (v /. nav)
  | _ -> `Null

let handle_var svc id req =
  with_done_run svc id req (fun job ->
      let rows = persisted_rows job in
      let summary measure =
        List.find_opt (fun r -> r.view = "summary" && r.measure = measure) rows
      in
      let nav_value =
        match summary "nav" with Some r -> Some r.value | None -> None
      in
      let nav = match nav_value with Some v -> `Float v | None -> `Null in
      let var_rows =
        List.filter (fun r -> r.view = "summary" && r.measure = "var") rows
      in
      let pair_key r =
        ( Option.value (slice_int_opt r "horizon_days") ~default:0,
          Option.value (slice_float_opt r "confidence") ~default:0. )
      in
      let results =
        var_rows
        |> List.filter_map (fun vr ->
               let h, conf = pair_key vr in
               let es =
                 List.find_opt
                   (fun r ->
                     r.view = "summary" && r.measure = "es"
                     && Option.value (slice_int_opt r "horizon_days") ~default:0
                        = h
                     && abs_float
                          (Option.value
                             (slice_float_opt r "confidence")
                             ~default:0.
                          -. conf)
                        < 1e-12)
                   rows
               in
               Some (vr, es, h, conf))
        |> List.sort (fun (_, _, ha, ca) (_, _, hb, cb) ->
               match Int.compare ha hb with 0 -> Float.compare ca cb | n -> n)
        |> List.map (fun (vr, es, h, conf) ->
               `Assoc
                 [
                   ("confidence", `Float conf);
                   ("horizon_days", `Int h);
                   ("var", `Float vr.value);
                   ( "es",
                     match es with Some r -> `Float r.value | None -> `Null );
                   ( "var_pct_nav",
                     pct_of_nav_json ~nav:nav_value (Some vr.value) );
                   ( "es_pct_nav",
                     pct_of_nav_json ~nav:nav_value
                       (Option.map (fun r -> r.value) es) );
                 ])
      in
      let var_limit =
        match job.Job.var_limit with
        | None -> `Null
        | Some v -> Run.var_limit_result_to_yojson v
      in
      let ucits_fields =
        match summary "ucits_var_pct_nav" with
        | None -> []
        | Some r ->
            let field key =
              match slice_field r key with Some v -> v | None -> `Null
            in
            [
              ("var_pct_nav", `Float r.value);
              ("limit", field "limit");
              ("breach", field "breach");
              ("confidence", field "confidence");
              ("horizon_days", field "horizon_days");
              ("method", field "method");
            ]
      in
      let ucits =
        match ucits_fields with
        | [] -> []
        | fields -> [ ("ucits", `Assoc fields) ]
      in
      json_response
        (`Assoc
           ([
              ("run_id", `String job.Job.id);
              ("as_of", `String (Calendar.to_string job.Job.as_of));
              ("base_currency", `String job.Job.base_currency);
              ("nav", nav);
              ( "horizon_method",
                `String
                  (Config.horizon_method_to_string
                     job.Job.config.Config.horizon_method) );
              ("results", `List results);
              ("var_limit", var_limit);
            ]
           @ ucits)))

let component_param req ~key =
  match query_filter req key with
  | None -> Ok None
  | Some (`Value v) -> Ok (Some v)
  | Some `Empty -> Error (field_error key (key ^ " must not be empty"))

let allowed_dimensions =
  [ "portfolio"; "position"; "issuer"; "sector"; "country"; "currency" ]

let handle_component_var svc id req =
  with_done_run svc id req (fun job ->
      match
        let open Result in
        let ( let* ) = bind in
        let* dimension = component_param req ~key:"dimension" in
        let dimension = Option.value dimension ~default:"position" in
        let* () =
          if List.mem dimension allowed_dimensions then Ok ()
          else
            Error
              (field_error "dimension"
                 ("unknown component dimension: " ^ dimension))
        in
        let* horizon_param = component_param req ~key:"horizon" in
        let* horizon =
          match horizon_param with
          | None -> Ok None
          | Some s -> (
              try
                let h = int_of_string s in
                if h <= 0 then
                  Error (field_error "horizon" "horizon must be a positive int")
                else Ok (Some h)
              with Failure _ ->
                Error
                  (field_error "horizon"
                     ("horizon must be a positive int, got " ^ s)))
        in
        Ok (dimension, horizon)
      with
      | Error e -> Errors.respond e
      | Ok (dimension, horizon_param) ->
          let rows = persisted_rows job in
          let nav =
            match
              List.find_opt
                (fun r -> r.view = "summary" && r.measure = "nav")
                rows
            with
            | Some r -> Some r.value
            | None -> None
          in
          let component_rows =
            List.filter (fun r -> r.view = "component") rows
          in
          let available_horizons =
            component_rows
            |> List.filter_map (fun r -> slice_int_opt r "horizon_days")
            |> List.sort_uniq Int.compare
          in
          let available_horizons =
            if available_horizons <> [] then available_horizons
            else List.sort_uniq Int.compare job.Job.config.Config.horizons
          in
          let horizon =
            match horizon_param with
            | Some h -> h
            | None -> ( match available_horizons with h :: _ -> h | [] -> 1)
          in
          if not (List.mem horizon available_horizons) then
            Errors.respond
              (field_error "horizon"
                 (Printf.sprintf "horizon %d is not computed for run %s" horizon
                    job.Job.id))
          else
            let matching =
              List.filter
                (fun r ->
                  r.view = "component"
                  && r.dimension = Some dimension
                  && slice_int_opt r "horizon_days" = Some horizon)
                rows
            in
            let by_key = Hashtbl.create 32 in
            List.iter
              (fun r ->
                let key = Option.value r.key ~default:"" in
                let existing =
                  Hashtbl.find_opt by_key key |> Option.value ~default:[]
                in
                Hashtbl.replace by_key key (r :: existing))
              matching;
            let keys =
              Hashtbl.to_seq_keys by_key |> List.of_seq
              |> List.sort String.compare
            in
            let items =
              List.map
                (fun key ->
                  let rows_for_key = Hashtbl.find by_key key |> List.rev in
                  let measure name =
                    List.find_opt (fun r -> r.measure = name) rows_for_key
                  in
                  let sample = List.hd rows_for_key in
                  let confidence =
                    slice_float_opt sample "confidence"
                    |> Option.value
                         ~default:job.Job.config.Config.component_confidence
                  in
                  let horizon_days =
                    slice_int_opt sample "horizon_days"
                    |> Option.value ~default:horizon
                  in
                  let method_name =
                    slice_string_opt sample "component_var_method"
                    |> Option.value ~default:"band_weighted"
                  in
                  let var_value =
                    Option.map (fun r -> r.value) (measure "var")
                  in
                  let es_value = Option.map (fun r -> r.value) (measure "es") in
                  `Assoc
                    [
                      ("dimension", `String dimension);
                      ("key", `String key);
                      ( "var",
                        match var_value with
                        | Some v -> `Float v
                        | None -> `Null );
                      ( "es",
                        match es_value with Some v -> `Float v | None -> `Null
                      );
                      ("var_pct_nav", pct_of_nav_json ~nav var_value);
                      ("es_pct_nav", pct_of_nav_json ~nav es_value);
                      ("confidence", `Float confidence);
                      ("horizon_days", `Int horizon_days);
                      ("component_var_method", `String method_name);
                      ( "value_currency",
                        match sample.value_currency with
                        | None -> `Null
                        | Some c -> `String c );
                    ])
                keys
            in
            json_response
              (`Assoc [ ("items", `List items); ("next_cursor", `Null) ]))

let exposures_param req =
  match query_filter req "instrument_id" with
  | None -> Ok None
  | Some (`Value v) -> Ok (Some v)
  | Some `Empty ->
      Error (field_error "instrument_id" "instrument_id must not be empty")

let handle_exposures svc id req =
  with_done_run svc id req (fun job ->
      match exposures_param req with
      | Error e -> Errors.respond e
      | Ok instrument_filter ->
          let rows = persisted_rows job in
          let exposure_rows =
            List.filter
              (fun r ->
                r.view = "exposures"
                &&
                match instrument_filter with
                | None -> true
                | Some instrument_id ->
                    r.dimension = Some "position" && r.key = Some instrument_id)
              rows
          in
          let order = ref [] in
          let groups = Hashtbl.create 32 in
          let group_key r =
            let dim = Option.value r.dimension ~default:"" in
            let key = match r.key with None -> "\000" | Some k -> k in
            dim ^ "\001" ^ key
          in
          List.iter
            (fun r ->
              let k = group_key r in
              match Hashtbl.find_opt groups k with
              | None ->
                  order := k :: !order;
                  Hashtbl.replace groups k [ r ]
              | Some rs -> Hashtbl.replace groups k (r :: rs))
            exposure_rows;
          let items =
            List.rev !order
            |> List.map (fun k ->
                   let rs = Hashtbl.find groups k |> List.rev in
                   let sample = List.hd rs in
                   let measures = Hashtbl.create 16 in
                   let measure_order = ref [] in
                   (* Per-instrument analytics (yield, duration, convexity) are
                      repeated identically on share-class duplicate rows; take
                      the instrument-level value once instead of summing it. *)
                   let non_additive = function
                     | "ytm" | "mac_duration" | "mod_duration"
                     | "mod_duration_ytm" | "convexity" | "convexity_eff" ->
                         true
                     | _ -> false
                   in
                   let key_rate_order = ref [] in
                   let key_rates = Hashtbl.create 16 in
                   List.iter
                     (fun r ->
                       if r.measure = "krd01" then
                         match
                           ( slice_string_opt r "curve",
                             slice_string_opt r "tenor" )
                         with
                         | Some curve, Some tenor -> (
                             match
                               Hashtbl.find_opt key_rates (curve, tenor)
                             with
                             | None ->
                                 key_rate_order :=
                                   (curve, tenor) :: !key_rate_order;
                                 Hashtbl.replace key_rates (curve, tenor)
                                   r.value
                             | Some v ->
                                 Hashtbl.replace key_rates (curve, tenor)
                                   (v +. r.value))
                         | _ -> ()
                       else
                         match Hashtbl.find_opt measures r.measure with
                         | None ->
                             measure_order := r.measure :: !measure_order;
                             Hashtbl.replace measures r.measure r.value
                         | Some v ->
                             Hashtbl.replace measures r.measure
                               (if non_additive r.measure then v
                                else v +. r.value))
                     rs;
                   let measures_json =
                     List.rev !measure_order
                     |> List.map (fun m ->
                            (m, `Float (Hashtbl.find measures m)))
                   in
                   let key_rates_json =
                     List.rev !key_rate_order
                     |> List.map (fun ((curve, tenor) as kr) ->
                            `Assoc
                              [
                                ("curve", `String curve);
                                ("tenor", `String tenor);
                                ("value", `Float (Hashtbl.find key_rates kr));
                              ])
                   in
                   let type_json =
                     List.find_map
                       (fun r ->
                         match slice_string_opt r "type" with
                         | Some s -> Some (`String s)
                         | None -> None)
                       rs
                     |> Option.value ~default:`Null
                   in
                   let currency =
                     List.find_map (fun r -> r.value_currency) rs
                   in
                   `Assoc
                     [
                       ( "key",
                         match sample.key with
                         | None -> `Null
                         | Some s -> `String s );
                       ( "dimension",
                         match sample.dimension with
                         | None -> `Null
                         | Some s -> `String s );
                       ("type", type_json);
                       ("measures", `Assoc measures_json);
                       ("key_rates", `List key_rates_json);
                       ( "value_currency",
                         match currency with
                         | None -> `Null
                         | Some c -> `String c );
                     ])
          in
          json_response
            (`Assoc [ ("items", `List items); ("next_cursor", `Null) ]))

let starts_with ~prefix s =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let horizon_days_of_key key =
  let len = String.length key in
  if len > 1 && key.[0] = 'h' then
    match int_of_string_opt (String.sub key 1 (len - 1)) with
    | Some h -> h
    | None -> 0
  else 0

let sort_horizons horizons =
  List.sort
    (fun a b ->
      let ha = horizon_days_of_key a and hb = horizon_days_of_key b in
      match Int.compare ha hb with 0 -> String.compare a b | n -> n)
    horizons

let json_of_option f = function None -> `Null | Some v -> f v

let stress_group (r : row) =
  let key = Option.value r.key ~default:"" in
  let kind = Option.value (slice_string_opt r "kind") ~default:"" in
  (key, kind)

let macro_scenario_of_job (job : Job.t) id =
  List.find_opt
    (fun (sc : Stress.scenario) -> String.equal sc.Stress.id id)
    job.Job.config.Config.stress_macro

let stress_item_json (job : Job.t) ((id, kind), rs) =
  let measure name = List.find_opt (fun r -> r.measure = name) rs in
  let first_string key = List.find_map (fun r -> slice_string_opt r key) rs in
  let first_int key = List.find_map (fun r -> slice_int_opt r key) rs in
  let macro = starts_with ~prefix:"macro_" kind in
  let macro_scenario = if macro then macro_scenario_of_job job id else None in
  let label =
    match first_string "label" with
    | Some _ as label -> label
    | None ->
        Option.map
          (fun (sc : Stress.scenario) -> sc.Stress.label)
          macro_scenario
  in
  let window_field pick =
    match first_string pick with
    | Some _ as d -> d
    | None -> (
        match macro_scenario with
        | None -> None
        | Some (sc : Stress.scenario) -> (
            match sc.Stress.window with
            | None -> None
            | Some (a, b) ->
                Some (Calendar.to_string (if pick = "start" then a else b))))
  in
  let pnl = Option.map (fun r -> r.value) (measure "pnl") in
  let pct = Option.map (fun r -> r.value) (measure "pnl_pct_nav") in
  `Assoc
    [
      ("id", `String id);
      ("kind", `String kind);
      ("label", json_of_option (fun s -> `String s) label);
      ( "horizon_days",
        json_of_option (fun h -> `Int h) (first_int "horizon_days") );
      ("start", json_of_option (fun s -> `String s) (window_field "start"));
      ("end", json_of_option (fun s -> `String s) (window_field "end"));
      ("pnl", json_of_option (fun v -> `Float v) pnl);
      ("pnl_pct_nav", json_of_option (fun v -> `Float v) pct);
      ("macro", `Bool macro);
    ]

let stress_items_json (job : Job.t) =
  let stress_rows =
    List.filter
      (fun r ->
        r.view = "stress" && (r.measure = "pnl" || r.measure = "pnl_pct_nav"))
      (persisted_rows job)
  in
  let order = ref [] in
  let groups = Hashtbl.create 16 in
  List.iter
    (fun r ->
      let k = stress_group r in
      match Hashtbl.find_opt groups k with
      | None ->
          order := k :: !order;
          Hashtbl.replace groups k [ r ]
      | Some rs -> Hashtbl.replace groups k (r :: rs))
    stress_rows;
  List.rev !order
  |> List.map (fun k ->
         stress_item_json job (k, List.rev (Hashtbl.find groups k)))

let stress_model_json (job : Job.t) =
  match List.assoc_opt "stress_model" job.Job.diagnostics with
  | Some (`Assoc _ as sm) -> sm
  | _ -> `Null

let handle_stress svc id req =
  with_done_run svc id req (fun job ->
      json_response
        (`Assoc
           [
             ("base_currency", `String job.Job.base_currency);
             ("items", `List (stress_items_json job));
             ("stress_model", stress_model_json job);
           ]))

let pnl_markers_json (rows : row list) horizon =
  let matching measure =
    List.filter
      (fun r ->
        r.view = "summary" && r.measure = measure
        && slice_int_opt r "horizon_days" = Some horizon)
      rows
  in
  let es_rows = matching "es" in
  matching "var"
  |> List.filter_map (fun vr ->
         match slice_float_opt vr "confidence" with
         | None -> None
         | Some confidence ->
             let es =
               List.find_opt
                 (fun r ->
                   match slice_float_opt r "confidence" with
                   | Some c -> abs_float (c -. confidence) < 1e-12
                   | None -> false)
                 es_rows
             in
             let json =
               `Assoc
                 [
                   ("confidence", `Float confidence);
                   ("var", `Float vr.value);
                   ( "es",
                     match es with Some r -> `Float r.value | None -> `Null );
                 ]
             in
             Some (confidence, json))
  |> List.sort (fun (a, _) (b, _) -> Float.compare a b)
  |> List.map snd

let method_string (job : Job.t) =
  match job.Job.config.Config.method_ with
  | Config.Historical -> "historical"
  | Config.Montecarlo -> "montecarlo"

let handle_pnl svc id req =
  with_done_run svc id req (fun job ->
      match query_filter req "h" with
      | Some `Empty -> Errors.respond (field_error "h" "h must not be empty")
      | filter -> (
          let selected =
            match filter with
            | Some (`Value h) -> (
                match List.assoc_opt h job.Job.pnl with
                | Some a -> Ok [ (h, a) ]
                | None ->
                    Error
                      (field_error "h"
                         (Printf.sprintf "unknown horizon %s for run %s" h
                            job.Job.id)))
            | None -> Ok job.Job.pnl
            | Some `Empty -> assert false
          in
          match selected with
          | Error e -> Errors.respond e
          | Ok entries ->
              let rows = persisted_rows job in
              let series =
                List.map
                  (fun (h, a) ->
                    let horizon_days = horizon_days_of_key h in
                    ( h,
                      `Assoc
                        [
                          ("horizon_days", `Int horizon_days);
                          ("n_scenarios", `Int (Array.length a));
                          ( "pnl",
                            `List
                              (List.map (fun x -> `Float x) (Array.to_list a))
                          );
                          ("markers", `List (pnl_markers_json rows horizon_days));
                        ] ))
                  entries
              in
              json_response
                (`Assoc
                   [
                     ("run_id", `String job.Job.id);
                     ("as_of", `String (Calendar.to_string job.Job.as_of));
                     ("base_currency", `String job.Job.base_currency);
                     ("method", `String (method_string job));
                     ( "horizon_method",
                       `String
                         (Config.horizon_method_to_string
                            job.Job.config.Config.horizon_method) );
                     ("series", `Assoc series);
                   ])))

let portfolio_entity_req =
  Caqti_type.(string ->? string) "SELECT entity_id FROM portfolios WHERE id = ?"

let portfolio_history_req =
  Caqti_type.(
    t2 string string
    ->* t7 string string (option string) (option string) (option string)
          (option string) string)
    "SELECT id, COALESCE(payload->>'status', status), payload->>'as_of', \
     payload->>'created', payload->>'finished', payload->>'error', CASE WHEN \
     jsonb_typeof(payload->'pnl') = 'object' THEN COALESCE((SELECT \
     jsonb_agg(k) FROM jsonb_object_keys(payload->'pnl') k), '[]'::jsonb) ELSE \
     '[]'::jsonb END::text FROM risk_runs WHERE entity_id = ? AND portfolio_id \
     = ? ORDER BY updated DESC"

let q_portfolio_entity conn portfolio_id =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.find_opt portfolio_entity_req portfolio_id))

let q_portfolio_history conn ~entity_id ~portfolio_id =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.collect_list portfolio_history_req (entity_id, portfolio_id)))

let parse_float_opt = function
  | None -> None
  | Some s -> ( try Some (float_of_string s) with Failure _ -> None)

let parse_pnl_horizons s =
  try
    match Yojson.Basic.from_string s with
    | `List xs ->
        xs
        |> List.filter_map (function `String h -> Some h | _ -> None)
        |> sort_horizons
    | _ -> []
  with Yojson.Json_error _ -> []

let history_item row =
  let id, status, as_of_s, created_s, finished_s, error_s, pnl_s = row in
  match (as_of_s, parse_float_opt created_s) with
  | Some as_of, Some created ->
      let json =
        `Assoc
          [
            ("id", `String id);
            ("status", `String status);
            ("as_of", `String as_of);
            ("created", `Float created);
            ( "finished",
              json_of_option (fun f -> `Float f) (parse_float_opt finished_s) );
            ("error", json_of_option (fun s -> `String s) error_s);
            ( "pnl_horizons",
              `List (List.map (fun h -> `String h) (parse_pnl_horizons pnl_s))
            );
          ]
      in
      (created, id, json)
  | _ ->
      let json =
        `Assoc
          [
            ("id", `String id);
            ("status", `String "failed");
            ("as_of", `String "1970-01-01");
            ("created", `Float 0.);
            ("finished", `Null);
            ("error", `String "stored payload unreadable");
            ("pnl_horizons", `List []);
          ]
      in
      (0., id, json)

let handle_portfolio_runs svc portfolio_id req =
  match Service.pg_conn svc with
  | None ->
      Errors.respond
        (unavailable
           "portfolio run history requires Postgres mode; start the API with \
            --db-url")
  | Some conn -> (
      q_portfolio_entity conn portfolio_id >>= function
      | None ->
          Errors.respond
            (Errors.not_found ~field:"id"
               ("no such portfolio: " ^ portfolio_id))
      | Some entity_id -> (
          match entity_of_request req with
          | Error e -> Errors.respond e
          | Ok requested_entity ->
              let entity_matches =
                match requested_entity with
                | None -> true
                | Some expected -> String.equal expected entity_id
              in
              if not entity_matches then
                Errors.respond
                  (Errors.not_found ~field:"id"
                     ("no such portfolio: " ^ portfolio_id))
              else
                q_portfolio_history conn ~entity_id ~portfolio_id
                >>= fun rows ->
                let items =
                  List.map history_item rows
                  |> List.sort (fun (ca, ia, _) (cb, ib, _) ->
                         match Float.compare cb ca with
                         | 0 -> String.compare ia ib
                         | n -> n)
                  |> List.map (fun (_, _, json) -> json)
                in
                json_response
                  (`Assoc [ ("items", `List items); ("next_cursor", `Null) ])))

let cancel_json (job : Job.t) cancel_requested =
  `Assoc
    [
      ("id", `String job.Job.id);
      ("status", `String (Job.string_of_status job.Job.status));
      ("cancel_requested", `Bool cancel_requested);
    ]

let handle_cancel svc id req =
  Lwt.catch
    (fun () ->
      load_scoped_run svc id req >>= function
      | Error e -> Errors.respond e
      | Ok job ->
          if Job.is_terminal job.Job.status then
            json_response ~status:`OK (cancel_json job false)
          else
            Service.cancel svc id >>= fun cancelled ->
            json_response ~status:`Accepted (cancel_json cancelled true))
    (function
      | Not_found ->
          Errors.respond (Errors.not_found ~field:"id" ("no such run: " ^ id))
      | exn -> Errors.respond (Errors.internal (Printexc.to_string exn)))

let handle svc meth path req _body =
  try
    match (meth, path) with
    | `GET, [ "entities" ] ->
        Some
          (Lwt.catch
             (fun () -> handle_entities svc)
             (fun exn ->
               Errors.respond (Errors.internal (Printexc.to_string exn))))
    | `GET, [ "entities"; entity_id; "portfolios" ] ->
        Some
          (Lwt.catch
             (fun () -> handle_entity_portfolios svc entity_id)
             (fun exn ->
               Errors.respond (Errors.internal (Printexc.to_string exn))))
    | `GET, [ "portfolios"; portfolio_id ] ->
        Some
          (Lwt.catch
             (fun () -> handle_portfolio svc portfolio_id req)
             (fun exn ->
               Errors.respond (Errors.internal (Printexc.to_string exn))))
    | `GET, [ "runs"; id ] -> Some (handle_run svc id req)
    | `GET, [ "runs"; id; "var" ] -> Some (handle_var svc id req)
    | `GET, [ "runs"; id; "component-var" ] ->
        Some (handle_component_var svc id req)
    | `GET, [ "runs"; id; "exposures" ] -> Some (handle_exposures svc id req)
    | `GET, [ "runs"; id; "stress" ] -> Some (handle_stress svc id req)
    | `GET, [ "runs"; id; "pnl" ] -> Some (handle_pnl svc id req)
    | `GET, [ "portfolios"; portfolio_id; "runs" ] ->
        Some
          (Lwt.catch
             (fun () -> handle_portfolio_runs svc portfolio_id req)
             (fun exn ->
               Errors.respond (Errors.internal (Printexc.to_string exn))))
    | `POST, [ "runs"; id; "cancel" ] -> Some (handle_cancel svc id req)
    | _ -> None
  with exn -> Some (Errors.respond (Errors.internal (Printexc.to_string exn)))

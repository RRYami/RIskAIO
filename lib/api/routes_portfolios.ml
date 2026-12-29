(** RIS-28 portfolio run route: [POST /v1/portfolios/:id/runs].

    Loads the stored portfolio, latest position snapshot on or before [as_of],
    reference instruments, market data and macro inputs server-side from
    Postgres and submits a normal background run. Inline holdings/instruments/
    marketdata uploads are rejected; memory-only mode returns 503. *)

open Risk_core
open Risk_engine

let json_response ?(status = `OK) j =
  let headers = Cohttp.Header.init_with "content-type" "application/json" in
  Cohttp_lwt_unix.Server.respond_string ~headers ~status
    ~body:(Yojson.Basic.to_string j) ()

let field_error field message = Errors.validation ~field message

type request = { as_of : Calendar.date; config : Yojson.Basic.t option }

let rejected_fields = [ "holdings"; "instruments"; "marketdata" ]
let allowed_fields = [ "as_of"; "config" ]

let parse_request body =
  try
    let j = Yojson.Basic.from_string body in
    match j with
    | `Assoc fields -> (
        let key_error (k, _) =
          if List.mem k rejected_fields then
            Some
              (field_error k
                 (Printf.sprintf
                    "inline %s is not accepted on portfolio runs; the \
                     portfolio is loaded server-side"
                    k))
          else if not (List.mem k allowed_fields) then
            Some (field_error k (Printf.sprintf "unknown field %S" k))
          else None
        in
        match List.find_map key_error fields with
        | Some e -> Error e
        | None -> (
            match List.assoc_opt "as_of" fields with
            | None -> Error (field_error "as_of" "as_of is required")
            | Some (`String as_of_s) -> (
                try
                  let as_of = Calendar.of_string as_of_s in
                  let config =
                    match List.assoc_opt "config" fields with
                    | None | Some `Null -> Ok None
                    | Some (`Assoc _ as v) -> (
                        match Config.parse_partial_yojson v with
                        | Ok _ -> Ok (Some v)
                        | Error (e : Config.field_error) ->
                            let field =
                              if e.field = "" then "config"
                              else "config." ^ e.field
                            in
                            Error (field_error field e.message))
                    | Some _ -> Error (field_error "config" "expected object")
                  in
                  match config with
                  | Ok config -> Ok { as_of; config }
                  | Error _ as e -> e
                with Calendar.Invalid_date m ->
                  Error (field_error "as_of" ("invalid as_of: " ^ m)))
            | Some _ -> Error (field_error "as_of" "expected string")))
    | _ -> Error (field_error "body" "expected object")
  with Yojson.Json_error m ->
    Error (field_error "body" ("malformed JSON: " ^ m))

let entity_id_of_request req =
  match Uri.get_query_param (Cohttp.Request.uri req) "entity_id" with
  | Some s when String.trim s <> "" -> Ok (String.trim s)
  | _ ->
      Error
        (field_error "entity_id"
           "query parameter entity_id is required for portfolio runs")

let handle_post svc portfolio_id req body =
  let open Lwt.Infix in
  Cohttp_lwt.Body.to_string body >>= fun body_s ->
  match parse_request body_s with
  | Error e -> Errors.respond e
  | Ok request -> (
      match entity_id_of_request req with
      | Error e -> Errors.respond e
      | Ok entity_id -> (
          match Service.pg_conn svc with
          | None ->
              Errors.respond
                (Errors.make ~status:`Service_unavailable ~code:"unavailable"
                   ~field:""
                   "portfolio runs require Postgres mode; start the API with \
                    --db-url (memory-only mode has no portfolio data)")
          | Some conn -> (
              Portfolio_loader.load conn ~entity_id ~portfolio_id
                ~as_of:request.as_of ~request_config:request.config
              >>= function
              | Error e -> Errors.respond e
              | Ok loaded ->
                  Service.submit
                    ~entity_id:loaded.Portfolio_loader.portfolio.entity_id
                    ~portfolio_id:loaded.portfolio.id
                    ~portfolio_settings:loaded.portfolio_settings_json
                    ~positions_snapshot:loaded.positions_json
                    ~instruments_snapshot:loaded.instruments_json
                    ~input_metadata:loaded.input_metadata
                    ~input_hash:loaded.input_hash svc ~inputs:loaded.inputs
                    ~config:loaded.config
                  >>= fun job ->
                  json_response ~status:`Accepted
                    (Job.to_yojson ~with_rows:false job))))

let handle svc meth path req body =
  match (meth, path) with
  | `POST, [ "portfolios"; portfolio_id; "runs" ] ->
      Some
        (Lwt.catch
           (fun () -> handle_post svc portfolio_id req body)
           (fun exn ->
             Errors.respond (Errors.internal (Printexc.to_string exn))))
  | _ -> None

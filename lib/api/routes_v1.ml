(** `/v1` routes and the shared run-request parser (RIS-24).

    Route modules implement {!Route} and are listed once in {!routes}; adding a
    route is a small registration in this module. The server strips the
    leading ["v1"] segment and calls {!dispatch} once. Legacy `/api/runs*`
    routes reuse {!Runs.handle} and {!parse_run_request}. *)

open Risk_core
open Risk_engine

let ( let* ) = Result.bind

let json_response ?(status = `OK) j =
  let headers = Cohttp.Header.init_with "content-type" "application/json" in
  Cohttp_lwt_unix.Server.respond_string ~headers ~status
    ~body:(Yojson.Basic.to_string j) ()

let field_error field message = Errors.validation ~field message

let parse_request_body body =
  try Ok (Yojson.Basic.from_string body)
  with Yojson.Json_error m ->
    Error (field_error "body" ("malformed JSON: " ^ m))

let with_field field f =
  try Ok (f ())
  with
  | Yojson.Basic.Util.Type_error (m, _) -> Error (field_error field m)
  | Yojson.Json_error m -> Error (field_error field ("bad JSON: " ^ m))
  | Money.Invalid_decimal m -> Error (field_error field m)
  | Invalid_argument m -> Error (field_error field m)
  | Failure m -> Error (field_error field m)
  | Calendar.Invalid_date m ->
      Error (field_error field ("invalid date: " ^ m))

let parse_holding index j =
  let base = Printf.sprintf "holdings[%d]" index in
  let check_decimal key =
    try
      (match Yojson.Basic.Util.member key j with
      | `String s -> ignore (Money.decimal_of_string s)
      | _ -> ());
      Ok ()
    with Money.Invalid_decimal m -> Error (field_error (base ^ "." ^ key) m)
  in
  let* () = check_decimal "quantity" in
  let* () = check_decimal "market_value_local" in
  let* () = check_decimal "price" in
  with_field base (fun () -> Holdings.row_of_yojson j)

let parse_holdings = function
  | `List items ->
      let rec go i acc = function
        | [] -> Ok (List.rev acc)
        | item :: rest ->
            let* row = parse_holding i item in
            go (i + 1) (row :: acc) rest
      in
      go 0 [] items
  | _ -> Error (field_error "holdings" "expected array")

let require fields key =
  match List.assoc_opt key fields with
  | None -> Error (field_error key (key ^ " is required"))
  | Some v -> Ok v

let require_string fields key =
  match require fields key with
  | Error _ as e -> e
  | Ok (`String s) -> Ok s
  | Ok _ -> Error (field_error key "expected string")

let parse_run_config j =
  match Config.of_partial_yojson j with
  | Ok config -> Ok config
  | Error { Config.field = rel; message } ->
      let field = if rel = "" then "config" else "config." ^ rel in
      Error (field_error field message)

(* [config] is optional; omitted and [{}] both produce [Config.default]. *)
let parse_run_request body =
  let* j = parse_request_body body in
  match j with
  | `Assoc fields ->
      let allowed =
        [
          "as_of";
          "base_currency";
          "holdings";
          "instruments";
          "marketdata";
          "config";
          "surf_fits";
        ]
      in
      let* () =
        match List.find_opt (fun (k, _) -> not (List.mem k allowed)) fields with
        | None -> Ok ()
        | Some (k, _) ->
            Error (field_error k (Printf.sprintf "unknown field %S" k))
      in
      let* as_of_s = require_string fields "as_of" in
      let* as_of =
        try Ok (Calendar.of_string as_of_s)
        with Calendar.Invalid_date m ->
          Error (field_error "as_of" ("invalid as_of: " ^ m))
      in
      let* base_currency = require_string fields "base_currency" in
      let* holdings =
        let* v = require fields "holdings" in
        parse_holdings v
      in
      let* instruments =
        let* v = require fields "instruments" in
        match v with
        | `List _ ->
            with_field "instruments" (fun () ->
                Refdata.instruments_of_yojson v)
        | _ -> Error (field_error "instruments" "expected array")
      in
      let* bundle =
        let* v = require fields "marketdata" in
        match v with
        | `Assoc _ ->
            with_field "marketdata" (fun () ->
                Marketdata.bundle_of_yojson v)
        | _ -> Error (field_error "marketdata" "expected object")
      in
      let* config =
        match List.assoc_opt "config" fields with
        | None -> parse_run_config `Null
        | Some v -> parse_run_config v
      in
      let* surf_fits =
        match List.assoc_opt "surf_fits" fields with
        | None | Some `Null -> Ok []
        | Some (`Assoc l) ->
            let rec go acc = function
              | [] -> Ok (List.rev acc)
              | (u, v) :: rest -> (
                  try
                    let fit = Ssvi_calibration.of_yojson v in
                    go ((u, fit) :: acc) rest
                  with
                  | Yojson.Basic.Util.Type_error (m, _) ->
                      Error (field_error ("surf_fits." ^ u) m)
                  | Invalid_argument m ->
                      Error (field_error ("surf_fits." ^ u) m)
                  | Failure m ->
                      Error (field_error ("surf_fits." ^ u) m)
                  | Calendar.Invalid_date m ->
                      Error (field_error ("surf_fits." ^ u) m))
            in
            go [] l
        | Some _ -> Error (field_error "surf_fits" "expected object")
      in
      Ok
        ( Run.
            {
              holdings;
              instruments;
              bundle;
              as_of;
              base_currency;
              row_portfolios = None;
              surf_fits;
            },
          config )
  | _ -> Error (field_error "body" "expected object")

let submit svc body =
  let open Lwt.Infix in
  Cohttp_lwt.Body.to_string body >>= fun s ->
  match parse_run_request s with
  | Error e -> Errors.respond e
  | Ok (inputs, config) ->
      Lwt.catch
        (fun () ->
          Service.submit svc ~inputs ~config >>= fun job ->
          json_response ~status:`Accepted
            (Job.to_yojson ~with_rows:false job))
        (function
          | Run.Engine_config_error m ->
              Errors.respond (field_error "config" m)
          | exn -> Errors.respond (Errors.internal (Printexc.to_string exn)))

let catch_internal f =
  Lwt.catch f (fun exn ->
      Errors.respond (Errors.internal (Printexc.to_string exn)))

let handle_runs svc meth path req body =
  let open Lwt.Infix in
  match (meth, path) with
  | `POST, [ "runs" ] -> Some (submit svc body)
  | `GET, [ "runs" ] ->
      Some
        (catch_internal (fun () ->
             Service.list svc >>= fun jobs ->
             json_response
               (`List (List.map (Job.to_yojson ~with_rows:false) jobs))))
  | `GET, [ "runs"; id ] ->
      Some
        (catch_internal (fun () ->
             Service.get svc id >>= function
             | None ->
                 Errors.respond
                   (Errors.not_found ~field:"id" ("no such run: " ^ id))
             | Some job -> json_response (Job.to_yojson job)))
  | `GET, [ "runs"; id; "pnl" ] ->
      Some
        (catch_internal (fun () ->
             Service.get svc id >>= function
             | None ->
                 Errors.respond
                   (Errors.not_found ~field:"id" ("no such run: " ^ id))
             | Some job -> (
                 let uri = Cohttp.Request.uri req in
                 match Uri.get_query_param uri "h" with
                 | None ->
                     Errors.respond
                       (field_error "h" "missing query param h (e.g. ?h=h1)")
                 | Some h -> (
                     match List.assoc_opt h job.Job.pnl with
                     | None ->
                         Errors.respond
                           (Errors.not_found ~field:"h"
                              ("no pnl for horizon " ^ h))
                     | Some a ->
                         json_response
                           (`Assoc
                              [
                                ("horizon", `String h);
                                ( "pnl",
                                  `List
                                    (List.map
                                       (fun x -> `Float x)
                                       (Array.to_list a)) );
                              ])))))
  | `DELETE, [ "runs"; id ] ->
      Some
        (Lwt.catch
           (fun () ->
             Service.cancel svc id >>= fun job ->
             json_response (Job.to_yojson ~with_rows:false job))
           (function
             | Not_found ->
                 Errors.respond
                   (Errors.not_found ~field:"id" ("no such run: " ^ id))
             | exn -> Errors.respond (Errors.internal (Printexc.to_string exn))))
  | _ -> None

module type Route = sig
  val handle :
    Service.t ->
    Cohttp.Code.meth ->
    string list ->
    Cohttp.Request.t ->
    Cohttp_lwt.Body.t ->
    (Cohttp.Response.t * Cohttp_lwt.Body.t) Lwt.t option
end

module Runs : Route = struct
  let handle = handle_runs
end

(** Module-registration convention: add new route modules to this list. *)
let routes : (module Route) list =
  [ (module Routes_v1_results); (module Runs); (module Routes_portfolios) ]

(** Dispatch a path already stripped of the leading ["v1"] segment. *)
let dispatch svc meth path req body =
  let rec go = function
    | [] -> None
    | (module R : Route) :: rest -> (
        match R.handle svc meth path req body with
        | Some _ as r -> r
        | None -> go rest)
  in
  go routes

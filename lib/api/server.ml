(** REST + JSON API (P7d). Thin HTTP skin over [Service]: JSON in, job out.
    All engine-input parsing reuses the existing fixture bridges, so the wire
    contract is exactly the file contract.

    Routes:
    - GET  /health                  liveness
    - POST /api/runs                {as_of, base_currency, holdings,
                                     instruments, marketdata, config,
                                     surf_fits?} -> 202 {id, status, ...}
    - GET  /api/runs                [{id, status, ...}] (no rows)
    - GET  /api/runs/:id            full job (rows included)
    - GET  /api/runs/:id/pnl?h=h1   {"horizon", "pnl": [...]}
    - DELETE /api/runs/:id          cancel
    - Any /v1/* route dispatches through [Routes_v1.dispatch]; `/v1/runs*`
      mirrors the legacy `/api/runs*` routes.

    CORS allowlisted origins and OPTIONS preflight are handled by {!Cors}
    before routing; error responses receive the same CORS headers. *)

let json_response ?(status = `OK) j =
  let headers = Cohttp.Header.init_with "content-type" "application/json" in
  Cohttp_lwt_unix.Server.respond_string ~headers ~status
    ~body:(Yojson.Basic.to_string j) ()

let not_found msg = Errors.respond (Errors.not_found msg)

let callback ?(cors = Cors.empty) svc _conn req body =
  Cors.apply cors req (fun () ->
      let handle () =
        let uri = Cohttp.Request.uri req in
        let meth = Cohttp.Request.meth req in
        let path =
          Uri.path uri |> String.split_on_char '/'
          |> List.filter (fun s -> s <> "")
        in
        match (meth, path) with
        | `GET, [ "health" ] ->
            json_response
              (`Assoc
                 [
                   ("status", `String "ok"); ("service", `String "risk-ai-api");
                 ])
        | _, "api" :: ("runs" :: _ as rest) -> (
            match Routes_v1.handle_runs svc meth rest req body with
            | Some response -> response
            | None -> not_found "unknown route")
        | _, "v1" :: rest -> (
            match Routes_v1.dispatch svc meth rest req body with
            | Some response -> response
            | None -> not_found "unknown route")
        | _, _ -> not_found "unknown route"
      in
      Lwt.catch handle (fun exn ->
          Errors.respond (Errors.internal (Printexc.to_string exn))))

let start ?(cors = Cors.empty) svc ~port =
  Cohttp_lwt_unix.Server.create ~mode:(`TCP (`Port port))
    (Cohttp_lwt_unix.Server.make
       ~callback:(fun conn req body -> callback ~cors svc conn req body)
       ())

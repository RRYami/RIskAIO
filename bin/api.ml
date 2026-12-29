(** risk-ai-api: REST + JSON worker for the risk engine (P7d).

    Memory store by default; pass --db-url postgresql://... to persist runs in
    Postgres (run db/runs.sql migration first).

    usage: risk-ai-api [--port N] [--db-url URL] [--cors-origin ORIGIN] CORS
    origins default to the comma-separated [CORS_ALLOWED_ORIGINS] environment
    variable; repeat [--cors-origin] to override it. *)

open Risk_api

let () =
  let port = ref 8080 and db_url = ref "" and cors_origins = ref [] in
  Arg.parse
    [
      ("--port", Arg.Set_int port, "N listen port (default 8080)");
      ("--db-url", Arg.Set_string db_url, "URL Postgres connection string");
      ( "--cors-origin",
        Arg.String (fun s -> cors_origins := !cors_origins @ [ s ]),
        "ORIGIN allowed browser origin (repeatable)" );
    ]
    (fun _ -> ())
    "risk-ai-api [--port N] [--db-url URL] [--cors-origin ORIGIN]";
  let cors =
    match
      match !cors_origins with
      | [] -> Cors.of_env ()
      | origins -> Cors.of_list origins
    with
    | Ok cors -> cors
    | Error msg ->
        prerr_endline ("invalid CORS configuration: " ^ msg);
        exit 2
  in
  let svc =
    if !db_url = "" then Service.make (Service.of_mem (Store.Mem.make ()))
    else
      let conn =
        Lwt_main.run
          (let open Lwt.Infix in
           Pg.connect !db_url >>= fun c ->
           Pg.migrate c >>= fun () -> Lwt.return c)
      in
      Service.make ~macro_loader:(Macro_loader.of_pg conn) (Service.of_pg conn)
  in
  Printf.printf "risk-ai-api listening on :%d (store=%s)\n%!" !port
    (if !db_url = "" then "memory" else "postgres");
  Lwt_main.run (Server.start ~cors svc ~port:!port)

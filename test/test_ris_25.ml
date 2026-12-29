(** RIS-25 tests: CORS exact origin allowlist, OPTIONS preflight on legacy and
    `/v1` routes, error responses, and configuration validation. No fixtures
    required. *)

let api_svc () =
  Risk_api.Service.make (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))

let cors s =
  match Risk_api.Cors.of_string s with
  | Ok c -> c
  | Error msg -> Alcotest.failf "unexpected CORS config error: %s" msg

let call ?cors ?(headers = []) ?(body = "") svc meth path =
  let req =
    Cohttp.Request.make ~meth
      ~headers:(Cohttp.Header.of_list headers)
      (Uri.of_string ("http://x" ^ path))
  in
  let run =
    match cors with
    | None ->
        Risk_api.Server.callback svc () req (Cohttp_lwt.Body.of_string body)
    | Some cors ->
        Risk_api.Server.callback ~cors svc () req
          (Cohttp_lwt.Body.of_string body)
  in
  Lwt_main.run
    (let open Lwt.Infix in
     run >>= fun (resp, resp_body) ->
     Cohttp_lwt.Body.to_string resp_body >|= fun resp_body ->
     (Cohttp.Code.code_of_status (Cohttp.Response.status resp), resp, resp_body))

let header resp name = Cohttp.Header.get (Cohttp.Response.headers resp) name

let check_header resp name expected =
  Alcotest.(check (option string))
    ("header " ^ name) expected (header resp name)

let check_no_header resp name =
  Alcotest.(check (option string))
    ("absent header " ^ name) None (header resp name)

let origin_headers origin = [ ("origin", origin) ]

let preflight_headers origin =
  [
    ("origin", origin);
    ("access-control-request-method", "POST");
    ("access-control-request-headers", "content-type");
  ]

let () =
  let open Risk_api.Cors in
  Alcotest.run "risk-ai-ris-25"
    [
      ( "config",
        [
          ( "parse-and-validate",
            `Quick,
            fun () ->
              Alcotest.(check bool)
                "empty string is disabled" true
                (of_string "" = Ok []);
              Alcotest.(check bool)
                "whitespace is disabled" true
                (of_string "   " = Ok []);
              Alcotest.(check bool)
                "single origin" true
                (of_string "http://localhost:5173"
                = Ok [ "http://localhost:5173" ]);
              Alcotest.(check bool)
                "multiple origins trim entries" true
                (of_string "http://localhost:5173, https://app.example.com"
                = Ok [ "http://localhost:5173"; "https://app.example.com" ]);
              Alcotest.(check bool)
                "env unset is disabled" true
                (of_env ~get:(fun _ -> None) () = Ok []);
              Alcotest.(check bool)
                "env reads allowlist" true
                (of_env
                   ~get:(fun name ->
                     if name = env_var then
                       Some "http://localhost:5173,https://app.example.com"
                     else None)
                   ()
                = Ok [ "http://localhost:5173"; "https://app.example.com" ]);
              let invalid =
                [
                  "*";
                  "http://*.example.com";
                  "http://localhost:5173/";
                  "http://localhost:5173/path";
                  "http://localhost:5173?x=1";
                  "http://localhost:5173#frag";
                  "http://user@localhost:5173";
                  "localhost:5173";
                  "ftp://localhost:5173";
                  "not an origin";
                  "http://localhost:5173, *";
                  "http://localhost:5173,";
                  ",http://localhost:5173";
                  "HTTP://localhost:5173";
                  "Http://localhost:5173";
                  "http://LOCALHOST:5173";
                  "https://App.example.com";
                  "http://localhost:65536";
                  "https://example.com:70000";
                  "http://localhost:0";
                  "http://localhost:";
                ]
              in
              List.iter
                (fun raw ->
                  match of_string raw with
                  | Error _ -> ()
                  | Ok _ ->
                      Alcotest.failf "expected invalid CORS config: %S" raw)
                invalid;
              (match of_string "http://LOCALHOST:5173" with
              | Error msg ->
                  Alcotest.(check bool)
                    "uppercase host error mentions origin" true
                    (String.length msg > 0
                    && String.starts_with ~prefix:"invalid CORS origin" msg)
              | Ok _ -> Alcotest.fail "expected uppercase host to be invalid");
              match of_string "http://localhost:65536" with
              | Error msg ->
                  Alcotest.(check bool)
                    "port error mentions port" true
                    (String.length msg > 0
                    && String.starts_with ~prefix:"invalid CORS origin" msg)
              | Ok _ -> Alcotest.fail "expected out-of-range port to be invalid"
          );
        ] );
      ( "http",
        [
          ( "allowed-origin",
            `Quick,
            fun () ->
              let svc = api_svc () in
              let c = cors "http://localhost:5173" in
              let code, resp, body =
                call ~cors:c
                  ~headers:(origin_headers "http://localhost:5173")
                  svc `GET "/health"
              in
              Alcotest.(check int) "status" 200 code;
              Alcotest.(check bool) "health body" true (String.length body > 0);
              check_header resp "access-control-allow-origin"
                (Some "http://localhost:5173");
              check_header resp "vary" (Some "Origin");
              check_no_header resp "access-control-allow-credentials";
              let code, resp, _ =
                call ~cors:c
                  ~headers:(origin_headers "http://localhost:5173")
                  svc `GET "/v1/runs"
              in
              Alcotest.(check int) "v1 status" 200 code;
              check_header resp "access-control-allow-origin"
                (Some "http://localhost:5173");
              let code, resp, _ =
                call ~cors:c
                  ~headers:(origin_headers "http://localhost:5173")
                  svc `GET "/api/runs"
              in
              Alcotest.(check int) "legacy status" 200 code;
              check_header resp "access-control-allow-origin"
                (Some "http://localhost:5173") );
          ( "disallowed-origin",
            `Quick,
            fun () ->
              let svc = api_svc () in
              let c = cors "http://localhost:5173" in
              let code, resp, _ =
                call ~cors:c
                  ~headers:(origin_headers "http://evil.example")
                  svc `GET "/health"
              in
              Alcotest.(check int) "status" 200 code;
              check_no_header resp "access-control-allow-origin";
              check_header resp "vary" (Some "Origin");
              check_no_header resp "access-control-allow-credentials";
              let code, resp, _ =
                call ~cors:c
                  ~headers:(origin_headers "http://evil.example")
                  svc `GET "/v1/runs"
              in
              Alcotest.(check int) "v1 status" 200 code;
              check_no_header resp "access-control-allow-origin" );
          ( "multiple-origins",
            `Quick,
            fun () ->
              let svc = api_svc () in
              let c = cors "http://localhost:5173, https://app.example.com" in
              List.iter
                (fun origin ->
                  let code, resp, _ =
                    call ~cors:c ~headers:(origin_headers origin) svc `GET
                      "/health"
                  in
                  Alcotest.(check int) ("status " ^ origin) 200 code;
                  check_header resp "access-control-allow-origin" (Some origin))
                [ "http://localhost:5173"; "https://app.example.com" ];
              let _, resp, _ =
                call ~cors:c
                  ~headers:(origin_headers "http://other.example")
                  svc `GET "/health"
              in
              check_no_header resp "access-control-allow-origin" );
          ( "no-origin-header",
            `Quick,
            fun () ->
              let svc = api_svc () in
              let c = cors "http://localhost:5173" in
              let code, resp, _ = call ~cors:c svc `GET "/health" in
              Alcotest.(check int) "status" 200 code;
              check_no_header resp "access-control-allow-origin";
              check_header resp "vary" (Some "Origin");
              let code, resp, _ =
                call ~cors:c ~headers:(preflight_headers "") svc `OPTIONS
                  "/v1/runs"
              in
              Alcotest.(check int) "preflight without origin" 204 code;
              check_no_header resp "access-control-allow-origin" );
          ( "preflight-routes",
            `Quick,
            fun () ->
              let svc = api_svc () in
              let c = cors "http://localhost:5173" in
              let allowed = "http://localhost:5173" in
              List.iter
                (fun path ->
                  let code, resp, body =
                    call ~cors:c
                      ~headers:(preflight_headers allowed)
                      svc `OPTIONS path
                  in
                  Alcotest.(check int) ("preflight status " ^ path) 204 code;
                  Alcotest.(check string) ("empty body " ^ path) "" body;
                  check_header resp "access-control-allow-origin" (Some allowed);
                  check_header resp "access-control-allow-methods"
                    (Some "GET, POST, PUT, PATCH, DELETE, OPTIONS");
                  check_header resp "access-control-allow-headers"
                    (Some "Content-Type, Authorization, Idempotency-Key");
                  check_header resp "access-control-max-age" (Some "600");
                  check_header resp "vary" (Some "Origin");
                  check_no_header resp "access-control-allow-credentials")
                [
                  "/v1/portfolios/123/runs";
                  "/v1/runs";
                  "/api/runs";
                  "/api/runs/abc/pnl";
                  "/health";
                  "/unknown";
                ];
              let code, resp, _ =
                call ~cors:c
                  ~headers:(preflight_headers "http://evil.example")
                  svc `OPTIONS "/v1/portfolios/123/runs"
              in
              Alcotest.(check int) "disallowed preflight status" 204 code;
              check_no_header resp "access-control-allow-origin";
              check_header resp "access-control-allow-methods"
                (Some "GET, POST, PUT, PATCH, DELETE, OPTIONS");
              check_header resp "access-control-allow-headers"
                (Some "Content-Type, Authorization, Idempotency-Key") );
          ( "error-responses",
            `Quick,
            fun () ->
              let svc = api_svc () in
              let c = cors "http://localhost:5173" in
              let allowed = "http://localhost:5173" in
              let check_error path meth body =
                let code, resp, response_body =
                  call ~cors:c ~headers:(origin_headers allowed) ~body svc meth
                    path
                in
                Alcotest.(check bool) ("error status " ^ path) true (code >= 400);
                check_header resp "access-control-allow-origin" (Some allowed);
                check_header resp "vary" (Some "Origin");
                let json = Yojson.Basic.from_string response_body in
                ignore
                  Yojson.Basic.Util.(json |> member "error" |> member "code")
              in
              check_error "/v1/nope" `GET "";
              check_error "/api/runs/missing" `GET "";
              check_error "/api/runs" `POST "{" );
          ( "uncaught-exception",
            `Quick,
            fun () ->
              let svc = api_svc () in
              let c = cors "http://localhost:5173" in
              let allowed = "http://localhost:5173" in
              let req =
                Cohttp.Request.make ~meth:`POST
                  ~headers:(Cohttp.Header.of_list (origin_headers allowed))
                  (Uri.of_string "http://x/api/runs")
              in
              let body =
                Cohttp_lwt.Body.of_stream
                  (Lwt_stream.from (fun () -> Lwt.fail (Failure "body boom")))
              in
              let code, resp, response_body =
                Lwt_main.run
                  (let open Lwt.Infix in
                   Risk_api.Server.callback ~cors:c svc () req body
                   >>= fun (resp, body) ->
                   Cohttp_lwt.Body.to_string body >|= fun response_body ->
                   ( Cohttp.Code.code_of_status (Cohttp.Response.status resp),
                     resp,
                     response_body ))
              in
              Alcotest.(check int) "status" 500 code;
              check_header resp "access-control-allow-origin" (Some allowed);
              check_header resp "vary" (Some "Origin");
              let json = Yojson.Basic.from_string response_body in
              let open Yojson.Basic.Util in
              Alcotest.(check string)
                "error.code" "internal"
                (json |> member "error" |> member "code" |> to_string) );
          ( "empty-configuration",
            `Quick,
            fun () ->
              let svc = api_svc () in
              let code, resp, _ =
                call ~cors:Risk_api.Cors.empty
                  ~headers:(origin_headers "http://localhost:5173")
                  svc `GET "/health"
              in
              Alcotest.(check int) "status" 200 code;
              check_no_header resp "access-control-allow-origin";
              check_no_header resp "vary";
              check_no_header resp "access-control-allow-credentials";
              let code, resp, _ =
                call ~cors:Risk_api.Cors.empty
                  ~headers:(origin_headers "http://localhost:5173")
                  svc `GET "/v1/runs"
              in
              Alcotest.(check int) "v1 status" 200 code;
              check_no_header resp "access-control-allow-origin";
              let code, resp, _ =
                call ~cors:Risk_api.Cors.empty
                  ~headers:(preflight_headers "http://localhost:5173")
                  svc `OPTIONS "/v1/portfolios/123/runs"
              in
              Alcotest.(check int) "empty preflight status" 204 code;
              check_no_header resp "access-control-allow-origin";
              check_header resp "access-control-allow-methods"
                (Some "GET, POST, PUT, PATCH, DELETE, OPTIONS");
              check_header resp "access-control-allow-headers"
                (Some "Content-Type, Authorization, Idempotency-Key");
              (* default callback is also cross-origin disabled *)
              let code, resp, _ =
                call
                  ~headers:(origin_headers "http://localhost:5173")
                  svc `GET "/health"
              in
              Alcotest.(check int) "default status" 200 code;
              check_no_header resp "access-control-allow-origin" );
        ] );
    ]

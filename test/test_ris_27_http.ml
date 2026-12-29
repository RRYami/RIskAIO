(** RIS-27 HTTP tests: `/v1/runs` accepts partial configs with `var_limit`
    (including decimal-string `value` and `confidence`) and reports field-level
    validation errors. No fixtures required. *)

open Risk_engine

let api_svc () =
  Risk_api.Service.make (Risk_api.Service.of_mem (Risk_api.Store.Mem.make ()))

let call svc ?(body = "") meth path =
  let req = Cohttp.Request.make ~meth (Uri.of_string ("http://x" ^ path)) in
  Lwt_main.run
    (let open Lwt.Infix in
     Risk_api.Server.callback svc () req (Cohttp_lwt.Body.of_string body)
     >>= fun (resp, body) ->
     Cohttp_lwt.Body.to_string body >|= fun body ->
     ( Cohttp.Code.code_of_status (Cohttp.Response.status resp),
       Yojson.Basic.from_string body ))

let base_fields () =
  [
    ("as_of", `String "2024-08-22");
    ("base_currency", `String "EUR");
    ("holdings", `List []);
    ("instruments", `List []);
    ( "marketdata",
      `Assoc
        [
          ("prices", `List []);
          ("fx", `List []);
          ("curves", `List []);
          ("vols", `List []);
          ("spreads", `List []);
          ("dividends", `List []);
        ] );
  ]

let body_with_config config =
  Yojson.Basic.to_string (`Assoc (base_fields () @ [ ("config", config) ]))

let error_field_and_message body =
  match Yojson.Basic.from_string body with
  | `Assoc [ ("error", `Assoc fields) ] ->
      let get key =
        match List.assoc_opt key fields with
        | Some (`String s) -> s
        | _ -> Alcotest.failf "missing string error.%s" key
      in
      (get "code", get "message", get "field")
  | _ -> Alcotest.failf "bad error body: %s" body

let expect_http_validation svc ~body ~field =
  let code, resp = call svc ~body `POST "/v1/runs" in
  Alcotest.check Alcotest.int ("status for " ^ field) 400 code;
  let err_code, message, actual_field =
    error_field_and_message (Yojson.Basic.to_string resp)
  in
  Alcotest.check Alcotest.string "error.code" "validation" err_code;
  Alcotest.check Alcotest.string "error.field" field actual_field;
  Alcotest.check Alcotest.bool "non-empty message" true (message <> "")

let valid_partial_config =
  `Assoc
    [
      ("confidences", `List [ `Float 0.99 ]);
      ("horizons", `List [ `Int 1; `Int 5; `Int 20 ]);
      ( "var_limit",
        `Assoc
          [
            ("type", `String "pct_nav");
            ("value", `String "0.05");
            ("horizon_days", `Int 20);
            ("confidence", `String "0.99");
          ] );
    ]

let test_v1_runs_accepts_partial_config_var_limit () =
  let svc = api_svc () in
  let body = body_with_config valid_partial_config in
  let code, resp = call svc ~body `POST "/v1/runs" in
  Alcotest.check Alcotest.int "accepted" 202 code;
  let id = Yojson.Basic.Util.(resp |> member "id" |> to_string) in
  let cfg =
    match Lwt_main.run (Risk_api.Service.get svc id) with
    | Some job -> job.Risk_api.Job.config
    | None -> Alcotest.fail "submitted run not found in store"
  in
  Alcotest.check
    (Alcotest.list Alcotest.int)
    "horizons" [ 1; 5; 20 ] cfg.Config.horizons;
  Alcotest.check
    (Alcotest.list (Alcotest.float 1e-15))
    "confidences" [ 0.99 ] cfg.Config.confidences;
  match cfg.Config.var_limit with
  | None -> Alcotest.fail "var_limit missing"
  | Some l ->
      Alcotest.check Alcotest.bool "limit type" true
        (l.limit_type = Config.Pct_nav);
      Alcotest.check (Alcotest.float 1e-15) "limit value" 0.05 l.value;
      Alcotest.check Alcotest.int "limit horizon" 20 l.horizon_days;
      Alcotest.check (Alcotest.float 1e-15) "limit confidence" 0.99 l.confidence

let test_v1_runs_var_limit_field_errors () =
  let svc = api_svc () in
  let invalid_value =
    `Assoc
      [
        ("horizons", `List [ `Int 1; `Int 5; `Int 20 ]);
        ( "var_limit",
          `Assoc
            [
              ("type", `String "pct_nav");
              ("value", `String "not-a-decimal");
              ("horizon_days", `Int 20);
              ("confidence", `String "0.99");
            ] );
      ]
  in
  expect_http_validation svc
    ~body:(body_with_config invalid_value)
    ~field:"config.var_limit.value";
  let invalid_confidence =
    `Assoc
      [
        ("confidences", `List [ `Float 0.99 ]);
        ("horizons", `List [ `Int 1; `Int 5; `Int 20 ]);
        ( "var_limit",
          `Assoc
            [
              ("type", `String "pct_nav");
              ("value", `String "0.05");
              ("horizon_days", `Int 20);
              ("confidence", `String "not-a-decimal");
            ] );
      ]
  in
  expect_http_validation svc
    ~body:(body_with_config invalid_confidence)
    ~field:"config.var_limit.confidence"

let () =
  Alcotest.run "risk-ai-ris-27-http"
    [
      ( "v1-runs",
        [
          Alcotest.test_case "accepts-partial-config-var-limit" `Quick
            test_v1_runs_accepts_partial_config_var_limit;
          Alcotest.test_case "var-limit-field-errors" `Quick
            test_v1_runs_var_limit_field_errors;
        ] );
    ]

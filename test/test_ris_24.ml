(** RIS-24 tests: partial run configs merge over [Config.default], field-level
    validation errors, structured HTTP errors, `/v1` routing dispatch and
    loading previously persisted run payloads. No fixtures required. *)

open Risk_core
open Risk_engine

let parse_config j =
  match Config.of_partial_yojson j with
  | Ok c -> c
  | Error e ->
      Alcotest.failf "unexpected config error at %s: %s" e.Config.field
        e.message

let check_config label expected actual =
  Alcotest.check
    (Alcotest.testable
       (fun fmt c -> Yojson.Basic.pretty_print fmt (Config.to_yojson c))
       ( = ))
    label expected actual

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

let body_with ?config () =
  let fields =
    base_fields ()
    @ match config with None -> [] | Some c -> [ ("config", c) ]
  in
  Yojson.Basic.to_string (`Assoc fields)

let error_field_and_message body =
  match Yojson.Basic.from_string body with
  | `Assoc [ ("error", `Assoc fields) ] ->
      let get key =
        match List.assoc_opt key fields with
        | Some (`String s) -> s
        | _ -> Alcotest.failf "missing string error.%s" key
      in
      let code = get "code" in
      let message = get "message" in
      let field = get "field" in
      (code, message, field)
  | _ -> Alcotest.failf "bad error body: %s" body

let expect_http_validation svc ~body ~field =
  let code, resp = call svc ~body `POST "/api/runs" in
  Alcotest.check Alcotest.int ("status for " ^ field) 400 code;
  let err_code, message, actual_field =
    error_field_and_message (Yojson.Basic.to_string resp)
  in
  Alcotest.check Alcotest.string "error.code" "validation" err_code;
  Alcotest.check Alcotest.string "error.field" field actual_field;
  Alcotest.check Alcotest.bool "non-empty message" true (message <> "")

let expect_http_error svc ?body meth path ~status ~code =
  let actual_status, resp = call svc ?body meth path in
  Alcotest.check Alcotest.int ("status for " ^ path) status actual_status;
  let err_code, message, _ =
    error_field_and_message (Yojson.Basic.to_string resp)
  in
  Alcotest.check Alcotest.string ("error.code for " ^ path) code err_code;
  Alcotest.check Alcotest.bool "non-empty message" true (message <> "")

let post_job_config svc body =
  let code, resp = call svc ~body `POST "/api/runs" in
  Alcotest.check Alcotest.int "accepted" 202 code;
  let id =
    match resp with
    | `Assoc _ -> Yojson.Basic.Util.(resp |> member "id" |> to_string)
    | _ -> Alcotest.fail "expected JSON object response"
  in
  match Lwt_main.run (Risk_api.Service.get svc id) with
  | Some job -> job.Risk_api.Job.config
  | None -> Alcotest.fail "submitted run not found in store"

(* --- unit: merge and validation --- *)

let test_empty_and_partial_config () =
  let default = Config.default in
  check_config "empty object equals default" default
    (parse_config (`Assoc []));
  check_config "null equals default" default (parse_config `Null);
  check_config "single override changes only horizons"
    { default with horizons = [ 1; 20 ] }
    (parse_config
       (`Assoc [ ("horizons", `List [ `Int 1; `Int 20 ]) ]));
  check_config "explicit empty stress replaces starter library"
    { default with stress = [] }
    (parse_config (`Assoc [ ("stress", `List []) ]));
  check_config "explicit empty stress_macro" default
    (parse_config (`Assoc [ ("stress_macro", `List []) ]));
  check_config "explicit null top-level resets to default" default
    (parse_config
       (`Assoc [ ("history_days", `Null); ("stress", `Null) ]));
  check_config "explicit null backtest is None"
    { default with backtest = None }
    (parse_config (`Assoc [ ("backtest", `Null) ]));
  (* nested nullable/default fields *)
  let nested =
    parse_config
      (`Assoc
         [
           ( "stress",
             `List
               [
                 `Assoc
                   [
                     ("id", `String "S");
                     ("label", `String "S");
                     ( "shocks",
                       `List
                         [
                           `Assoc
                             [
                               ("kind", `String "fx");
                               ("size", `Float 0.1);
                               ("scope", `Null);
                               ("target", `Null);
                             ];
                         ] );
                     ("horizon_days", `Null);
                   ];
               ] );
         ])
  in
  let sc = List.hd nested.stress in
  Alcotest.check Alcotest.int "nested scenario null horizon defaults to 1" 1
    sc.horizon_days;
  let sh = List.hd sc.shocks in
  Alcotest.check Alcotest.bool "nested null scope/target defaults" true
    (sh.scope = Config.All && sh.target = None)

let full_config : Config.run_config =
  {
    method_ = Config.Montecarlo;
    confidences = [ 0.9; 0.99 ];
    horizons = [ 1; 5 ];
    horizon_method = Config.Overlapping;
    history_days = 300;
    weighting = Config.Brw;
    brw_lambda = 0.95;
    covariance = Config.Sample;
    ewma_lambda = 0.94;
    curve_pcs = 4;
    distribution = Config.Student_t;
    nu = 4.0;
    n_scenarios = 500;
    seed = 7;
    component_confidence = 0.95;
    ucits_limit = 0.1;
    stress =
      [
        {
          Config.id = "S";
          label = "S";
          shocks =
            [
              {
                Config.kind = Config.Equity;
                size = -0.1;
                scope = Config.Sector;
                target = Some "tech";
              };
            ];
          horizon_days = 2;
        };
      ];
    stress_macro =
      [
        {
          Stress.id = "M";
          label = "M";
          kind = Stress.Hypothetical;
          horizon_days = 2;
          shocks =
            [
              {
                Stress.factor_id = "EQ_TEST";
                value = -0.1;
                unit = "decimal";
              };
            ];
          window = Some (Calendar.of_string "2024-01-02", Calendar.of_string "2024-01-05");
        };
      ];
    historical_windows =
      [
        {
          Config.id = "W";
          start = Calendar.of_string "2024-01-02";
          end_ = Calendar.of_string "2024-01-05";
          horizon_days = 3;
        };
      ];
    worst_window_days = 10;
    worst_window_horizon_days = 2;
    chunk_size = 128;
    backtest = Some { Config.days = 250; confidence = 0.99 };
    vol_model = Config.Gaussian;
    vol_pcs = 2;
    vol_universe = [ "EQ:A" ];
  }

let test_full_config_unchanged () =
  check_config "full valid config roundtrips through partial parser"
    full_config
    (parse_config (Config.to_yojson full_config));
  check_config "default config to_yojson parses unchanged" Config.default
    (parse_config (Config.to_yojson Config.default))

(* --- HTTP: config acceptance and merge --- *)

let test_http_config_merge () =
  let svc = api_svc () in
  check_config "HTTP omitted config equals default" Config.default
    (post_job_config svc (body_with ()));
  check_config "HTTP empty config equals default" Config.default
    (post_job_config svc (body_with ~config:(`Assoc []) ()));
  check_config "HTTP single override"
    { Config.default with horizons = [ 1; 20 ] }
    (post_job_config svc
       (body_with
          ~config:(`Assoc [ ("horizons", `List [ `Int 1; `Int 20 ]) ])
          ()));
  check_config "HTTP full valid config unchanged" full_config
    (post_job_config svc (body_with ~config:(Config.to_yojson full_config) ()));
  check_config "HTTP explicit empty stress"
    { Config.default with stress = [] }
    (post_job_config svc
       (body_with ~config:(`Assoc [ ("stress", `List []) ]) ()));
  (* /v1 dispatch handles the same parser and routes *)
  let v1_config =
    let code, resp =
      call svc
        ~body:
          (body_with
             ~config:(`Assoc [ ("horizons", `List [ `Int 5 ]) ])
             ())
        `POST "/v1/runs"
    in
    Alcotest.check Alcotest.int "v1 accepted" 202 code;
    let id = Yojson.Basic.Util.(resp |> member "id" |> to_string) in
    let code, _ = call svc `GET ("/v1/runs/" ^ id) in
    Alcotest.check Alcotest.int "v1 get run" 200 code;
    match Lwt_main.run (Risk_api.Service.get svc id) with
    | Some job -> job.Risk_api.Job.config
    | None -> Alcotest.fail "v1 run missing"
  in
  check_config "HTTP /v1 partial config" { Config.default with horizons = [ 5 ] }
    v1_config;
  let code, resp = call svc `GET "/v1/nope" in
  Alcotest.check Alcotest.int "unknown v1 route" 404 code;
  let err_code, _, _ =
    error_field_and_message (Yojson.Basic.to_string resp)
  in
  Alcotest.check Alcotest.string "unknown route error.code" "not_found"
    err_code

(* --- HTTP: parse errors --- *)

let test_http_parse_errors () =
  let svc = api_svc () in
  let check_config_error label config field =
    expect_http_validation svc ~body:(body_with ~config ()) ~field;
    match Config.of_partial_yojson config with
    | Ok _ -> Alcotest.failf "%s: expected config error" label
    | Error e -> Alcotest.check Alcotest.string (label ^ " unit field") field
                  ("config." ^ e.Config.field)
  in
  check_config_error "wrong type" (`Assoc [ ("history_days", `String "500") ])
    "config.history_days";
  check_config_error "wrong array type" (`Assoc [ ("horizons", `String "1") ])
    "config.horizons";
  check_config_error "negative array element wrong type"
    (`Assoc [ ("horizons", `List [ `Int 1; `String "x" ]) ])
    "config.horizons[1]";
  check_config_error "wrong nested stress type"
    (`Assoc
       [
         ( "stress",
           `List
             [
               `Assoc
                 [
                   ("id", `String "S");
                   ("label", `String "S");
                   ("shocks", `List []);
                   ("horizon_days", `String "one");
                 ];
             ] );
       ])
    "config.stress[0].horizon_days";
  check_config_error "unknown config field" (`Assoc [ ("bogus", `Int 1) ])
    "config.bogus";
  check_config_error "unknown nested stress field"
    (`Assoc
       [
         ( "stress",
           `List
             [
               `Assoc
                 [
                   ("id", `String "S");
                   ("label", `String "S");
                   ("shocks", `List []);
                   ("bogus", `Int 1);
                 ];
             ] );
       ])
    "config.stress[0].bogus";
  check_config_error "invalid method enum"
    (`Assoc [ ("method", `String "magic") ])
    "config.method";
  check_config_error "invalid weighting enum"
    (`Assoc [ ("weighting", `String "magic") ])
    "config.weighting";
  check_config_error "invalid covariance enum"
    (`Assoc [ ("covariance", `String "magic") ])
    "config.covariance";
  check_config_error "invalid distribution enum"
    (`Assoc [ ("distribution", `String "magic") ])
    "config.distribution";
  check_config_error "invalid horizon_method enum"
    (`Assoc [ ("horizon_method", `String "magic") ])
    "config.horizon_method";
  check_config_error "invalid vol_model enum"
    (`Assoc [ ("vol_model", `String "magic") ])
    "config.vol_model";
  check_config_error "invalid nested shock kind"
    (`Assoc
       [
         ( "stress",
           `List
             [
               `Assoc
                 [
                   ("id", `String "S");
                   ("label", `String "S");
                   ( "shocks",
                     `List
                       [
                         `Assoc
                           [
                             ("kind", `String "magic");
                             ("size", `Float 0.1);
                           ];
                       ] );
                 ];
             ] );
       ])
    "config.stress[0].shocks[0].kind";
  check_config_error "invalid nested shock scope"
    (`Assoc
       [
         ( "stress",
           `List
             [
               `Assoc
                 [
                   ("id", `String "S");
                   ("label", `String "S");
                   ( "shocks",
                     `List
                       [
                         `Assoc
                           [
                             ("kind", `String "equity");
                             ("size", `Float 0.1);
                             ("scope", `String "magic");
                           ];
                       ] );
                 ];
             ] );
       ])
    "config.stress[0].shocks[0].scope";
  (* config itself wrong type *)
  let code, resp =
    call svc ~body:(body_with ~config:(`List []) ()) `POST "/api/runs"
  in
  Alcotest.check Alcotest.int "config array status" 400 code;
  let err_code, _, field =
    error_field_and_message (Yojson.Basic.to_string resp)
  in
  Alcotest.check Alcotest.string "config array code" "validation" err_code;
  Alcotest.check Alcotest.string "config array field" "config" field;
  (* unknown top-level field *)
  let body =
    Yojson.Basic.to_string
      (`Assoc (base_fields () @ [ ("surprise", `Int 1) ]))
  in
  expect_http_validation svc ~body ~field:"surprise";
  (* top-level wrong types *)
  let with_field key value =
    Yojson.Basic.to_string
      (`Assoc
         (List.map
            (fun (k, v) -> if k = key then (k, value) else (k, v))
            (base_fields ())))
  in
  expect_http_validation svc ~body:(with_field "as_of" (`Int 20240922))
    ~field:"as_of";
  expect_http_validation svc ~body:(with_field "holdings" (`String "nope"))
    ~field:"holdings";
  expect_http_validation svc ~body:(with_field "instruments" (`String "nope"))
    ~field:"instruments";
  expect_http_validation svc ~body:(with_field "marketdata" (`List []))
    ~field:"marketdata";
  (* invalid as_of value *)
  expect_http_validation svc
    ~body:(with_field "as_of" (`String "2026-13-99"))
    ~field:"as_of";
  (* malformed JSON *)
  let code, resp = call svc ~body:"{" `POST "/api/runs" in
  Alcotest.check Alcotest.int "malformed JSON status" 400 code;
  let err_code, message, field =
    error_field_and_message (Yojson.Basic.to_string resp)
  in
  Alcotest.check Alcotest.string "malformed JSON code" "validation" err_code;
  Alcotest.check Alcotest.string "malformed JSON field" "body" field;
  Alcotest.check Alcotest.bool "malformed JSON message" true (message <> "")

let test_http_holding_decimal_errors () =
  let svc = api_svc () in
  let holding ?(quantity = "10") ?(market_value_local = "100") ?(price = "10")
      () =
    `Assoc
      [
        ("instrument_id", `String "EQ:A");
        ("quantity", `String quantity);
        ("market_value_local", `String market_value_local);
        ("currency", `String "EUR");
        ("price", `String price);
        ("raw_identifier", `String "A");
        ("raw_identifier_type", `String "ISIN");
      ]
  in
  let body holdings =
    Yojson.Basic.to_string
      (`Assoc
         (List.map
            (fun (k, v) ->
              if k = "holdings" then (k, `List holdings) else (k, v))
            (base_fields ())))
  in
  let check ~path ~holdings ~field =
    let body = body holdings in
    let code, resp = call svc ~body `POST path in
    Alcotest.check Alcotest.int ("status for " ^ field) 400 code;
    let err_code, message, actual_field =
      error_field_and_message (Yojson.Basic.to_string resp)
    in
    Alcotest.check Alcotest.string "error.code" "validation" err_code;
    Alcotest.check Alcotest.string "error.field" field actual_field;
    Alcotest.check Alcotest.bool "non-empty message" true (message <> "")
  in
  check ~path:"/api/runs"
    ~holdings:[ holding ~quantity:"abc" () ]
    ~field:"holdings[0].quantity";
  check ~path:"/v1/runs"
    ~holdings:[ holding (); holding ~market_value_local:"not-a-decimal" () ]
    ~field:"holdings[1].market_value_local";
  check ~path:"/api/runs"
    ~holdings:[ holding ~price:"bad" () ]
    ~field:"holdings[0].price"

let failing_svc () =
  let fail _ = Lwt.fail (Failure "store boom") in
  let store : Risk_api.Service.store =
    {
      create = fail;
      update = fail;
      get = (fun _ -> Lwt.fail (Failure "store boom"));
      list = (fun () -> Lwt.fail (Failure "store boom"));
    }
  in
  {
    Risk_api.Service.store;
    flags = Hashtbl.create 4;
    mu = Lwt_mutex.create ();
    seq = 0;
  }

let test_http_internal_errors () =
  let svc = failing_svc () in
  expect_http_error svc `GET "/api/runs" ~status:500 ~code:"internal";
  expect_http_error svc `GET "/api/runs/run-x" ~status:500 ~code:"internal";
  expect_http_error svc `GET "/api/runs/run-x/pnl?h=h1" ~status:500
    ~code:"internal";
  expect_http_error svc ~body:(body_with ()) `POST "/api/runs" ~status:500
    ~code:"internal";
  expect_http_error svc `DELETE "/api/runs/run-x" ~status:500 ~code:"internal"

(* --- HTTP: every Config.validate rule has a code + field path --- *)

let stress_scenario ?(horizon_days = `Int 1) () =
  `Assoc
    [
      ("id", `String "S");
      ("label", `String "S");
      ("shocks", `List []);
      ("horizon_days", horizon_days);
    ]

let macro_scenario ~id ?(horizon_days = `Int 1) () =
  `Assoc
    [
      ("id", `String id);
      ("label", `String id);
      ("kind", `String "hypothetical");
      ("horizon_days", horizon_days);
      ("shocks", `List []);
      ("window", `Null);
    ]

let window_scenario ?(horizon_days = `Int 1) () =
  `Assoc
    [
      ("id", `String "W");
      ("start", `String "2024-01-02");
      ("end", `String "2024-01-05");
      ("horizon_days", horizon_days);
    ]

let test_http_validation_rules () =
  let svc = api_svc () in
  let check _label config field =
    expect_http_validation svc ~body:(body_with ~config ()) ~field
  in
  check "backtest days"
    (`Assoc
       [
         ("backtest", `Assoc [ ("days", `Int 1); ("confidence", `Float 0.99) ]);
       ])
    "config.backtest.days";
  check "backtest confidence"
    (`Assoc
       [
         ("backtest", `Assoc [ ("days", `Int 10); ("confidence", `Float 1.0) ]);
       ])
    "config.backtest.confidence";
  check "history_days" (`Assoc [ ("history_days", `Int 200) ])
    "config.history_days";
  check "confidences empty" (`Assoc [ ("confidences", `List []) ])
    "config.confidences";
  check "confidences element"
    (`Assoc [ ("confidences", `List [ `Float 0.95; `Float 1.2 ]) ])
    "config.confidences[1]";
  check "horizons empty" (`Assoc [ ("horizons", `List []) ])
    "config.horizons";
  check "horizons element"
    (`Assoc [ ("horizons", `List [ `Int 1; `Int 0 ]) ])
    "config.horizons[1]";
  check "curve_pcs high" (`Assoc [ ("curve_pcs", `Int 13) ])
    "config.curve_pcs";
  check "curve_pcs low" (`Assoc [ ("curve_pcs", `Int (-1)) ])
    "config.curve_pcs";
  check "stress_macro horizon"
    (`Assoc
       [
         ( "stress_macro",
           `List [ macro_scenario ~id:"M1" ~horizon_days:(`Int 0) () ] );
       ])
    "config.stress_macro[0].horizon_days";
  check "stress horizon"
    (`Assoc
       [
         ( "stress",
           `List [ stress_scenario ~horizon_days:(`Int (-1)) () ] );
       ])
    "config.stress[0].horizon_days";
  check "historical window horizon"
    (`Assoc
       [
         ( "historical_windows",
           `List [ window_scenario ~horizon_days:(`Int (-1)) () ] );
       ])
    "config.historical_windows[0].horizon_days";
  check "worst window horizon"
    (`Assoc [ ("worst_window_horizon_days", `Int (-1)) ])
    "config.worst_window_horizon_days";
  check "duplicate stress_macro ids"
    (`Assoc
       [
         ( "stress_macro",
           `List
             [
               macro_scenario ~id:"M" ();
               macro_scenario ~id:"M" ();
             ] );
       ])
    "config.stress_macro[1].id";
  check "montecarlo n_scenarios"
    (`Assoc
       [
         ("method", `String "montecarlo");
         ("n_scenarios", `Int 99);
       ])
    "config.n_scenarios";
  check "vol_pcs" (`Assoc [ ("vol_pcs", `Int (-1)) ]) "config.vol_pcs";
  check "bootstrap needs universe"
    (`Assoc [ ("vol_model", `String "bootstrap") ])
    "config.vol_universe";
  check "gaussian needs montecarlo"
    (`Assoc
       [
         ("vol_model", `String "gaussian");
         ("vol_universe", `List [ `String "EQ:A" ]);
       ])
    "config.vol_model"

(* --- regression: persisted run payload --- *)

let legacy_payload =
  {|
  {
    "id": "run-legacy-1",
    "created": 1700000000.0,
    "finished": 1700000001.0,
    "status": "done",
    "error": null,
    "as_of": "2024-08-22",
    "base_currency": "EUR",
    "config": {
      "method": "historical",
      "confidences": [0.95, 0.975, 0.99],
      "horizons": [1, 10, 20],
      "history_days": 500,
      "weighting": "equal",
      "brw_lambda": 0.99,
      "covariance": "ewma",
      "ewma_lambda": 0.97,
      "curve_pcs": 3,
      "distribution": "gaussian",
      "nu": 5.0,
      "n_scenarios": 10000,
      "seed": 0,
      "component_confidence": 0.99,
      "ucits_limit": 0.2,
      "stress": [],
      "historical_windows": [],
      "worst_window_days": 20,
      "chunk_size": 2000,
      "vol_model": null,
      "vol_pcs": null,
      "vol_universe": null
    },
    "diagnostics": {},
    "rows": [],
    "pnl": {"h1": [1.0, -2.0]}
  }
  |}

let test_persisted_payload () =
  let job =
    Risk_api.Job.payload_of_yojson (Yojson.Basic.from_string legacy_payload)
  in
  Alcotest.check Alcotest.string "persisted id" "run-legacy-1"
    job.Risk_api.Job.id;
  Alcotest.check Alcotest.string "persisted as_of" "2024-08-22"
    (Calendar.to_string job.Risk_api.Job.as_of);
  Alcotest.check Alcotest.int "persisted history" 500
    job.Risk_api.Job.config.Config.history_days;
  Alcotest.check Alcotest.bool "persisted old fields default" true
    (job.Risk_api.Job.config.Config.horizon_method = Config.Sqrt_h
    && job.Risk_api.Job.config.Config.vol_model = Config.Frozen
    && job.Risk_api.Job.config.Config.worst_window_horizon_days = 1);
  let roundtrip =
    Risk_api.Job.payload_of_yojson
      (Risk_api.Job.payload_to_yojson job)
  in
  Alcotest.check Alcotest.string "persisted roundtrip id" "run-legacy-1"
    roundtrip.Risk_api.Job.id

let () =
  Alcotest.run "risk-ai-ris-24"
    [
      ( "config",
        [
          Alcotest.test_case "empty-and-partial" `Quick
            test_empty_and_partial_config;
          Alcotest.test_case "full-unchanged" `Quick test_full_config_unchanged;
        ] );
      ( "http",
        [
          Alcotest.test_case "config-merge" `Quick test_http_config_merge;
          Alcotest.test_case "parse-errors" `Quick test_http_parse_errors;
          Alcotest.test_case "holding-decimal-errors" `Quick
            test_http_holding_decimal_errors;
          Alcotest.test_case "internal-errors" `Quick test_http_internal_errors;
          Alcotest.test_case "validation-rules" `Quick
            test_http_validation_rules;
        ] );
      ( "regression",
        [
          Alcotest.test_case "persisted-payload" `Quick
            test_persisted_payload;
        ] );
    ]

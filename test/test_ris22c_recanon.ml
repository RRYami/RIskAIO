(** RIS-22c: recanon only warm-starts from the previous converged canonical fit.
*)

open Risk_engine

let canon_exp = [| 0.3; 0.75 |]
let canon_k = [| -0.5; 0.0; 0.5 |]

let good_fit date : Ssvi_calibration.fit =
  {
    date;
    expiries = [| 0.25; 0.5; 1.0 |];
    u = [| -2.9; -2.7; -2.55; -0.42; 0.0; 0.41 |];
    fun_ = 0.;
    rmse_iv = 0.;
    nit = 0;
    converged = true;
    warm = false;
  }

let bad_fit date : Ssvi_calibration.fit =
  {
    date;
    expiries = [| 0.05 |];
    u = [| 3.68981686016; 26.5031610842; -8.02989337973; 37.2958200073 |];
    fun_ = 0.;
    rmse_iv = 0.;
    nit = 0;
    converged = true;
    warm = false;
  }

let expect_ok = function
  | Ssvi_calibration.Ok f -> f
  | Ssvi_calibration.Failed f ->
      Alcotest.failf "recanon failed on %s: %s" f.date f.reason

let check_bad_precondition (f : Ssvi_calibration.fit) =
  Alcotest.check Alcotest.bool "bad day not converged" false f.converged

let check_good_cold (f : Ssvi_calibration.fit) =
  Alcotest.check Alcotest.bool "good day converged" true f.converged;
  Alcotest.check Alcotest.bool "good day warm" false f.warm;
  if not (f.rmse_iv < 1e-9) then
    Alcotest.failf "good day cold rmse too large: %.17g" f.rmse_iv

let check_good_warm (f : Ssvi_calibration.fit) =
  Alcotest.check Alcotest.bool "good day converged" true f.converged;
  Alcotest.check Alcotest.bool "good day warm" true f.warm;
  if not (f.rmse_iv < 1e-9) then
    Alcotest.failf "good day warm rmse too large: %.17g" f.rmse_iv

let test_bad_then_good () =
  let outs =
    Ssvi_calibration.recanon
      [ bad_fit "bad"; good_fit "good" ]
      ~expiries:canon_exp ~k:canon_k
  in
  match outs with
  | [ bad; good ] ->
      check_bad_precondition (expect_ok bad);
      check_good_cold (expect_ok good)
  | _ -> Alcotest.fail "expected two recanon outcomes"

let test_good_bad_good () =
  let outs =
    Ssvi_calibration.recanon
      [ good_fit "good1"; bad_fit "bad"; good_fit "good2" ]
      ~expiries:canon_exp ~k:canon_k
  in
  match outs with
  | [ good1; bad; good2 ] ->
      check_good_cold (expect_ok good1);
      check_bad_precondition (expect_ok bad);
      check_good_warm (expect_ok good2)
  | _ -> Alcotest.fail "expected three recanon outcomes"

let test_good_good () =
  let outs =
    Ssvi_calibration.recanon
      [ good_fit "good1"; good_fit "good2" ]
      ~expiries:canon_exp ~k:canon_k
  in
  match outs with
  | [ good1; good2 ] ->
      check_good_cold (expect_ok good1);
      check_good_warm (expect_ok good2)
  | _ -> Alcotest.fail "expected two recanon outcomes"

let () =
  Alcotest.run "risk-ai-ris22c-recanon"
    [
      ( "recanon",
        [
          Alcotest.test_case "bad-then-good" `Quick test_bad_then_good;
          Alcotest.test_case "good-bad-good" `Quick test_good_bad_good;
          Alcotest.test_case "good-good" `Quick test_good_good;
        ] );
    ]

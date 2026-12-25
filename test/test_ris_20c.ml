(** RIS-20c: Brent bracket orientation (finding P2-14). *)

open Risk_engine

let brent f lo hi = Quotes.brent f lo hi ~tol:1e-12 ~maxiter:100

let assert_close name expected actual =
  let tol = Float.max (abs_float expected *. 1e-9) 1e-9 in
  if abs_float (actual -. expected) > tol then
    Alcotest.failf "%s: expected %.17g, got %.17g (tol %.3g)" name expected
      actual tol

let test_increasing () =
  assert_close "x" 0. (brent (fun x -> x) (-1.) 2.);
  assert_close "x-0.5" 0.5 (brent (fun x -> x -. 0.5) (-1.) 2.)

let test_decreasing () =
  assert_close "-x" 0. (brent (fun x -> -.x) (-1.) 2.);
  assert_close "0.5-x" 0.5 (brent (fun x -> 0.5 -. x) (-1.) 2.);
  assert_close "exp(-x)-1" 0. (brent (fun x -> exp (-.x) -. 1.) (-1.) 2.);
  assert_close "cos" (Float.pi /. 2.) (brent cos 1. 2.)

let test_bad_brackets () =
  Alcotest.check_raises "reversed" (Invalid_argument "brent: lo must be < hi")
    (fun () -> ignore (brent (fun x -> x) 2. (-1.)));
  Alcotest.check_raises "reversed-root-at-lo"
    (Invalid_argument "brent: lo must be < hi") (fun () ->
      ignore (brent (fun x -> x -. 2.) 2. (-1.)));
  Alcotest.check_raises "equal" (Invalid_argument "brent: lo must be < hi")
    (fun () -> ignore (brent (fun x -> x) 1. 1.));
  Alcotest.check_raises "both-positive"
    (Invalid_argument "brent: root not bracketed") (fun () ->
      ignore (brent (fun x -> x +. 1.) 0. 2.));
  Alcotest.check_raises "both-negative"
    (Invalid_argument "brent: root not bracketed") (fun () ->
      ignore (brent (fun x -> x -. 3.) 0. 1.))

let test_endpoint_roots () =
  assert_close "inc-lo" (-1.) (brent (fun x -> x +. 1.) (-1.) 2.);
  assert_close "inc-hi" 2. (brent (fun x -> x -. 2.) (-1.) 2.);
  assert_close "dec-lo" (-1.) (brent (fun x -> -.x -. 1.) (-1.) 2.);
  assert_close "dec-hi" 2. (brent (fun x -> 2. -. x) (-1.) 2.)

let test_non_finite () =
  let nan = Float.nan in
  Alcotest.check_raises "nan-value" (Invalid_argument "brent: non-finite f(lo)")
    (fun () -> ignore (brent (fun _ -> nan) 0. 2.));
  Alcotest.check_raises "nan-hi-value"
    (Invalid_argument "brent: non-finite f(hi)") (fun () ->
      ignore (brent (fun x -> if x = 2. then nan else x -. 1.) 0. 2.));
  Alcotest.check_raises "nan-lo-bound" (Invalid_argument "brent: non-finite lo")
    (fun () -> ignore (brent (fun x -> x) nan 2.));
  Alcotest.check_raises "nan-hi-bound" (Invalid_argument "brent: non-finite hi")
    (fun () -> ignore (brent (fun x -> x) (-1.) nan));
  Alcotest.check_raises "inf-hi-bound" (Invalid_argument "brent: non-finite hi")
    (fun () -> ignore (brent (fun x -> x) (-1.) Float.infinity))

let test_iv_roundtrip () =
  let s, k, r, q, sg = (100., 110., 0.02, 0.01, 0.3) in
  let t = Quotes.t_years ~date:"2024-08-21" ~expiry:"2025-02-20" in
  let px =
    (Options.black_scholes ~s:[| s |] ~k ~t ~r:[| r |]
       ~b:[| r -. q |]
       ~sigma:sg ~call:true).(0)
  in
  let qot : Quotes.quote =
    {
      date = "2024-08-21";
      underlying = "SOXX";
      expiry = "2025-02-20";
      right = Quotes.Call;
      strike = k;
      bid = px -. 0.05;
      ask = px +. 0.05;
      mid = px;
      spot = s;
      rate = r;
      div = q;
    }
  in
  Alcotest.check (Alcotest.float 1e-9) "iv" sg (Quotes.iv_of_quote qot ~t)

let () =
  Alcotest.run "risk-ai-ris-20c"
    [
      ( "brent",
        [
          Alcotest.test_case "increasing" `Quick test_increasing;
          Alcotest.test_case "decreasing" `Quick test_decreasing;
          Alcotest.test_case "bad-brackets" `Quick test_bad_brackets;
          Alcotest.test_case "endpoint-roots" `Quick test_endpoint_roots;
          Alcotest.test_case "non-finite" `Quick test_non_finite;
          Alcotest.test_case "iv-roundtrip" `Quick test_iv_roundtrip;
        ] );
    ]

(** RIS-12 tests: strict listed-option term validation (call_put, style) and
    rejection of expired options at book build. No fixtures required for the
    core cases; the optional mini-v1 check runs when RISK_AI_FIXTURES is set. *)

open Risk_core
open Risk_engine

let as_of = Calendar.of_string "2026-09-22"
let money s = Money.decimal_of_string s

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let assert_contains name hay needle =
  if not (contains hay needle) then
    Alcotest.failf "%s: expected %S in %S" name needle hay

let curve_grid curve_id base =
  List.map
    (fun (tenor, tenor_years) ->
      {
        Marketdata.date = as_of;
        curve_id;
        tenor;
        tenor_years;
        zero_rate = base +. (0.0005 *. tenor_years);
      })
    Marketdata.tenors

let bundle : Marketdata.bundle =
  {
    Marketdata.prices =
      [
        {
          Marketdata.instrument_id = "EQ-EUR";
          date = as_of;
          close = money "100.00";
          currency = "EUR";
        };
      ];
    fx =
      [
        { Marketdata.date = as_of; currency = "EUR"; rate_to_eur = money "1.0" };
        {
          Marketdata.date = as_of;
          currency = "USD";
          rate_to_eur = money "0.92";
        };
      ];
    curves = curve_grid "GOV:EA_AAA:EUR" 0.02;
    vols = [ { Marketdata.instrument_id = "EQ-EUR"; atm_vol_30d = 0.25 } ];
    spreads = [];
    dividends =
      [ { Marketdata.instrument_id = "EQ-EUR"; dividend_yield = 0.01 } ];
  }

let instrument iid ty ccy terms : Refdata.instrument_record =
  {
    Refdata.instrument_id = iid;
    inst_type = ty;
    currency = ccy;
    terms;
    overlay = false;
    base_instrument_id = None;
  }

let holding iid qty : Holdings.holding_row =
  {
    Holdings.instrument_id = iid;
    quantity = money qty;
    market_value_local = money "0";
    currency = "";
    price = None;
    raw_identifier = "";
    raw_identifier_type = "";
  }

let option_terms ?(call_put = "CALL") ?(style = "AMERICAN")
    ?(expiry = "2027-06-18") underlying =
  [
    ("underlying_instrument_id", `String underlying);
    ("strike", `Float 100.0);
    ("expiry", `String expiry);
    ("call_put", `String call_put);
    ("style", `String style);
    ("multiplier", `Float 100.0);
  ]

let option_book ?call_put ?style ?expiry () =
  let opt =
    instrument "OPT-EUR" Refdata.Listed_option "EUR"
      (option_terms ?call_put ?style ?expiry "EQ-EUR")
  in
  let instruments =
    [
      ("EQ-EUR", instrument "EQ-EUR" Refdata.Equity "EUR" []); ("OPT-EUR", opt);
    ]
  in
  let state = Market.market_state bundle as_of in
  Pricing.build_book [ holding "OPT-EUR" "1" ] instruments state "EUR" None

let price_book book =
  let state = Market.market_state bundle as_of in
  let factors =
    Market.build_factors bundle ~equity_ids:(Pricing.equity_ids book)
      ~fx_ccys:(Pricing.currencies book) ~curve_ccys:(Pricing.curve_ids book)
      ~history_days:None
  in
  let pricer = Pricing.make_pricer book state factors in
  (Pricing.base_values pricer).(0)

let option_value ?call_put ?style ?expiry () =
  price_book (option_book ?call_put ?style ?expiry ())

let expect_book_error f =
  try
    ignore (f ());
    Alcotest.fail "expected Pricing.Book_error"
  with Pricing.Book_error problems -> String.concat " | " problems

let check_float ?(tol = 1e-12) name expected actual =
  if not (abs_float (actual -. expected) <= tol) then
    Alcotest.failf "%s: expected %.17g, got %.17g" name expected actual

let test_call_put_variants () =
  let call0 = option_value ~call_put:"CALL" () in
  List.iter
    (fun v -> check_float ("call-" ^ v) call0 (option_value ~call_put:v ()))
    [ "CALL"; "Call"; "call"; "C"; " call " ];
  let put0 = option_value ~call_put:"PUT" () in
  List.iter
    (fun v -> check_float ("put-" ^ v) put0 (option_value ~call_put:v ()))
    [ "PUT"; "put"; "P"; " p " ];
  Alcotest.check Alcotest.bool "call-ne-put" true
    (abs_float (call0 -. put0) > 1e-6);
  let book = option_book ~call_put:" call " ~style:" american " () in
  match book.Pricing.options with
  | [ (o : Pricing.option_spec) ] ->
      Alcotest.check Alcotest.bool "stored-call" true o.Pricing.call;
      Alcotest.check Alcotest.string "stored-style" "AMERICAN" o.Pricing.style
  | _ -> Alcotest.fail "expected one option"

let test_bad_call_put () =
  List.iter
    (fun v ->
      let msg =
        expect_book_error (fun () -> ignore (option_book ~call_put:v ()))
      in
      assert_contains ("call_put=" ^ v) msg "holding row";
      assert_contains ("call_put-row0=" ^ v) msg "holding row 0";
      assert_contains ("call_put-msg=" ^ v) msg "bad term call_put")
    [ "X"; ""; "CALLS" ]

let test_style_variants () =
  let american = option_value ~style:"AMERICAN" () in
  check_float "american-lower" american (option_value ~style:"american" ());
  check_float "american-mixed" american (option_value ~style:"American" ());
  let european = option_value ~style:"EUROPEAN" () in
  check_float "european-lower" european (option_value ~style:"european" ());
  let book = option_book ~style:" european " () in
  (match book.Pricing.options with
  | [ (o : Pricing.option_spec) ] ->
      Alcotest.check Alcotest.string "stored-european" "EUROPEAN"
        o.Pricing.style
  | _ -> Alcotest.fail "expected one option");
  let msg =
    expect_book_error (fun () -> ignore (option_book ~style:"Euro" ()))
  in
  assert_contains "style-row" msg "holding row";
  assert_contains "style-msg" msg "bad term style"

let test_expiry_validation () =
  let msg =
    expect_book_error (fun () -> ignore (option_book ~expiry:"2026-09-18" ()))
  in
  assert_contains "expired-row" msg "holding row";
  assert_contains "expired-msg" msg "expired on 2026-09-18";
  let msg_eq =
    expect_book_error (fun () -> ignore (option_book ~expiry:"2026-09-22" ()))
  in
  assert_contains "expired-eq-msg" msg_eq "expired on 2026-09-22";
  let ok = option_value ~expiry:"2026-09-23" () in
  Alcotest.check Alcotest.bool "next-day-accepted" true
    (Float.is_finite ok && ok > 0.)

let replace_term terms k v = (k, v) :: List.remove_assoc k terms

let test_mini_v1 () =
  match Sys.getenv_opt "RISK_AI_FIXTURES" with
  | None -> Alcotest.skip ()
  | Some dir ->
      let inst_path = Filename.concat dir "instruments.json" in
      if not (Sys.file_exists inst_path) then Alcotest.skip ()
      else
        let open Yojson.Basic.Util in
        let manifest =
          Yojson.Basic.from_file (Filename.concat dir "manifest.json")
        in
        let as_of =
          manifest |> member "as_of" |> to_string |> Calendar.of_string
        in
        let instruments = Refdata.instruments_of_file inst_path in
        let holdings =
          Holdings.holdings_of_file (Filename.concat dir "holdings.json")
        in
        let bundle =
          Marketdata.bundle_of_file (Filename.concat dir "marketdata.json")
        in
        let opt_id, opt =
          List.find
            (fun (_, (i : Refdata.instrument_record)) ->
              i.inst_type = Refdata.Listed_option)
            instruments
        in
        let state = Market.market_state bundle as_of in
        let book0 = Pricing.build_book holdings instruments state "EUR" None in
        let factors =
          Market.build_factors bundle ~equity_ids:(Pricing.equity_ids book0)
            ~fx_ccys:(Pricing.currencies book0)
            ~curve_ccys:(Pricing.curve_ids book0) ~history_days:None
        in
        let option_pos =
          match book0.Pricing.options with
          | [ (o : Pricing.option_spec) ] -> o.Pricing.pos
          | _ -> Alcotest.fail "expected one mini-v1 option"
        in
        let value_with call_put =
          let opt' =
            {
              opt with
              Refdata.terms =
                replace_term opt.Refdata.terms "call_put" (`String call_put);
            }
          in
          let instruments' =
            List.map
              (fun (k, (i : Refdata.instrument_record)) ->
                if k = opt_id then (k, opt') else (k, i))
              instruments
          in
          let book =
            Pricing.build_book holdings instruments' state "EUR" None
          in
          let pricer = Pricing.make_pricer book state factors in
          (Pricing.base_values pricer).(option_pos)
        in
        let call = value_with "CALL" in
        check_float ~tol:0.01 "mini-call" 4356.385 call;
        List.iter
          (fun v ->
            check_float ~tol:1e-9 ("mini-call-" ^ v) call (value_with v))
          [ "Call"; "call"; "C" ];
        let put = value_with "PUT" in
        check_float ~tol:0.01 "mini-put" 3777.995 put;
        List.iter
          (fun v -> check_float ~tol:1e-9 ("mini-put-" ^ v) put (value_with v))
          [ "put"; "P" ]

let () =
  Alcotest.run "option-validation"
    [
      ( "ris-12",
        [
          Alcotest.test_case "call-put-variants" `Quick test_call_put_variants;
          Alcotest.test_case "bad-call-put" `Quick test_bad_call_put;
          Alcotest.test_case "style-variants" `Quick test_style_variants;
          Alcotest.test_case "expiry-validation" `Quick test_expiry_validation;
          Alcotest.test_case "mini-v1" `Quick test_mini_v1;
        ] );
    ]

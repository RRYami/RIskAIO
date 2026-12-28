(** RIS-22a tests: currency and price-row validation at book build (P3-1/P3-2,
    D12, memo G8).

    Covers non-ISO instrument currencies (including FX-forward legs), holding
    currency vs instrument currency with blank holdings treated as not supplied,
    price-row currency validation (instrument and underlying), and a
    fixture-gated mini-v1 build. *)

open Risk_core
open Risk_engine

let as_of = Calendar.of_string "2026-09-22"
let money s = Money.decimal_of_string s

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let assert_contains label hay needle =
  if not (contains hay needle) then
    Alcotest.failf "%s: expected %S in %S" label needle hay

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

let price_row ?(currency = "EUR") ?(iid = "EQ-EUR") () : Marketdata.price_row =
  {
    Marketdata.instrument_id = iid;
    date = as_of;
    close = money "100.00";
    currency;
  }

let default_prices = [ price_row () ]

let default_curves =
  curve_grid "GOV:EA_AAA:EUR" 0.02 @ curve_grid "GOV:US:USD" 0.035

let default_vols =
  [ { Marketdata.instrument_id = "EQ-EUR"; atm_vol_30d = 0.25 } ]

let default_dividends =
  [ { Marketdata.instrument_id = "EQ-EUR"; dividend_yield = 0.01 } ]

let bundle ?(prices = default_prices) ?(curves = default_curves)
    ?(vols = default_vols) ?(dividends = default_dividends) () :
    Marketdata.bundle =
  {
    Marketdata.prices;
    fx =
      [
        { Marketdata.date = as_of; currency = "EUR"; rate_to_eur = money "1.0" };
        {
          Marketdata.date = as_of;
          currency = "USD";
          rate_to_eur = money "0.92";
        };
      ];
    curves;
    vols;
    spreads = [];
    dividends;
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

let holding ?(currency = "") iid qty : Holdings.holding_row =
  {
    Holdings.instrument_id = iid;
    quantity = money qty;
    market_value_local = money "0";
    currency;
    price = None;
    raw_identifier = "";
    raw_identifier_type = "";
  }

let build ?(market = bundle ()) ?(base_currency = "EUR") instruments holdings =
  let state = Market.market_state market as_of in
  Pricing.build_book holdings instruments state base_currency None

let expect_book_error f =
  try
    ignore (f ());
    Alcotest.fail "expected Pricing.Book_error"
  with Pricing.Book_error problems -> String.concat " | " problems

let option_terms underlying =
  [
    ("underlying_instrument_id", `String underlying);
    ("strike", `Float 100.0);
    ("expiry", `String "2027-06-18");
    ("call_put", `String "CALL");
    ("style", `String "AMERICAN");
    ("multiplier", `Float 100.0);
  ]

let fx_forward_terms ~buy ~sell () =
  [
    ("buy_currency", `String buy);
    ("sell_currency", `String sell);
    ("buy_notional", `String "1000000.00");
    ("sell_notional", `String "900000.00");
    ("settlement_date", `String "2027-03-17");
  ]

let test_non_iso_instrument_currency () =
  List.iter
    (fun ccy ->
      let inst = instrument "EQ-BAD" Refdata.Equity ccy [] in
      let prices = [ price_row ~iid:"EQ-BAD" ~currency:"EUR" () ] in
      let msg =
        expect_book_error (fun () ->
            ignore
              (build ~market:(bundle ~prices ())
                 [ ("EQ-BAD", inst) ]
                 [ holding "EQ-BAD" "1" ]))
      in
      assert_contains ("non-iso-id " ^ ccy) msg "EQ-BAD";
      assert_contains ("non-iso-msg " ^ ccy) msg "non-ISO currency";
      if ccy <> "" then assert_contains ("non-iso-value " ^ ccy) msg ccy)
    [ "EURO"; "usd"; "XAU"; "" ]

let test_non_iso_underlying_currency () =
  let eq = instrument "EQ-BAD" Refdata.Equity "EURO" [] in
  let opt =
    instrument "OPT-EUR" Refdata.Listed_option "EUR" (option_terms "EQ-BAD")
  in
  let prices = [ price_row ~iid:"EQ-BAD" ~currency:"EURO" () ] in
  let msg =
    expect_book_error (fun () ->
        ignore
          (build ~market:(bundle ~prices ())
             [ ("EQ-BAD", eq); ("OPT-EUR", opt) ]
             [ holding "OPT-EUR" "1" ]))
  in
  assert_contains "under-id" msg "EQ-BAD";
  assert_contains "under-msg" msg "non-ISO currency";
  assert_contains "under-value" msg "EURO"

let test_non_iso_fx_forward_legs () =
  List.iter
    (fun (buy, sell, bad) ->
      let inst =
        instrument "FXF" Refdata.Fx_forward "EUR"
          (fx_forward_terms ~buy ~sell ())
      in
      let msg =
        expect_book_error (fun () ->
            ignore (build [ ("FXF", inst) ] [ holding "FXF" "1" ]))
      in
      assert_contains ("fx-id " ^ bad) msg "FXF";
      assert_contains ("fx-msg " ^ bad) msg "non-ISO currency";
      assert_contains ("fx-value " ^ bad) msg bad)
    [ ("EURO", "USD", "EURO"); ("EUR", "USX", "USX") ]

let test_holding_currency_mismatch () =
  let inst = instrument "EQ-EUR" Refdata.Equity "EUR" [] in
  List.iter
    (fun hccy ->
      let msg =
        expect_book_error (fun () ->
            ignore
              (build
                 [ ("EQ-EUR", inst) ]
                 [ holding ~currency:hccy "EQ-EUR" "1" ]))
      in
      assert_contains ("hold-id " ^ hccy) msg "EQ-EUR";
      assert_contains ("hold-row " ^ hccy) msg "holding row 0";
      assert_contains ("hold-msg " ^ hccy) msg "holding currency";
      assert_contains ("hold-value " ^ hccy) msg hccy;
      assert_contains ("hold-inst " ^ hccy) msg "EUR")
    [ "USD"; "eur" ]

let test_blank_holding_currency_accepted () =
  let inst = instrument "EQ-EUR" Refdata.Equity "EUR" [] in
  List.iter
    (fun hccy ->
      let book =
        build [ ("EQ-EUR", inst) ] [ holding ~currency:hccy "EQ-EUR" "1" ]
      in
      match book.Pricing.positions with
      | [ p ] ->
          Alcotest.check Alcotest.string ("position-ccy " ^ hccy) "EUR"
            p.Pricing.currency
      | _ -> Alcotest.failf "expected one position for holding %S" hccy)
    [ ""; "   "; "EUR"; " EUR " ]

let test_valid_matching_currencies () =
  let prices = [ price_row ~iid:"EQ-USD" ~currency:"USD" () ] in
  let market = bundle ~prices () in
  let state = Market.market_state market as_of in
  Alcotest.check
    (Alcotest.option Alcotest.string)
    "price-ccy-map" (Some "USD")
    (List.assoc_opt "EQ-USD" state.Market.price_ccy);
  let inst = instrument "EQ-USD" Refdata.Equity "USD" [] in
  let book =
    build ~market [ ("EQ-USD", inst) ] [ holding ~currency:"USD" "EQ-USD" "1" ]
  in
  match book.Pricing.positions with
  | [ p ] ->
      Alcotest.check Alcotest.string "position-ccy" "USD" p.Pricing.currency
  | _ -> Alcotest.fail "expected one position"

let test_price_row_currency_mismatch () =
  let prices = [ price_row ~iid:"EQ-EUR" ~currency:"USD" () ] in
  let inst = instrument "EQ-EUR" Refdata.Equity "EUR" [] in
  let msg =
    expect_book_error (fun () ->
        ignore
          (build ~market:(bundle ~prices ())
             [ ("EQ-EUR", inst) ]
             [ holding "EQ-EUR" "1" ]))
  in
  assert_contains "price-id" msg "EQ-EUR";
  assert_contains "price-row" msg "holding row 0";
  assert_contains "price-msg" msg "price-row currency";
  assert_contains "price-got" msg "USD";
  assert_contains "price-inst" msg "EUR"

let test_underlying_price_row_currency_mismatch () =
  let prices = [ price_row ~iid:"EQ-EUR" ~currency:"USD" () ] in
  let eq = instrument "EQ-EUR" Refdata.Equity "EUR" [] in
  let opt =
    instrument "OPT-EUR" Refdata.Listed_option "EUR" (option_terms "EQ-EUR")
  in
  let msg =
    expect_book_error (fun () ->
        ignore
          (build ~market:(bundle ~prices ())
             [ ("EQ-EUR", eq); ("OPT-EUR", opt) ]
             [ holding "OPT-EUR" "1" ]))
  in
  assert_contains "under-price-id" msg "OPT-EUR";
  assert_contains "under-price-under" msg "EQ-EUR";
  assert_contains "under-price-row" msg "holding row 0";
  assert_contains "under-price-msg" msg "price-row currency";
  assert_contains "under-price-got" msg "USD";
  assert_contains "under-price-inst" msg "EUR"

let test_mini_v1_fixture () =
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
        let state = Market.market_state bundle as_of in
        Alcotest.check Alcotest.bool "price-ccy-populated" true
          (state.Market.price_ccy <> []);
        List.iter
          (fun (r : Marketdata.price_row) ->
            if Calendar.equal r.date as_of then
              match List.assoc_opt r.instrument_id state.Market.price_ccy with
              | Some ccy ->
                  Alcotest.check Alcotest.string
                    ("price-ccy-" ^ r.instrument_id)
                    r.currency ccy
              | None ->
                  Alcotest.failf "missing price_ccy for %s" r.instrument_id)
          bundle.Marketdata.prices;
        let book = Pricing.build_book holdings instruments state "EUR" None in
        Alcotest.check Alcotest.bool "positions-nonempty" true
          (book.Pricing.positions <> [])

let () =
  Alcotest.run "risk-ai-ris-22a"
    [
      ( "ris-22a",
        [
          Alcotest.test_case "non-iso-instrument-currency" `Quick
            test_non_iso_instrument_currency;
          Alcotest.test_case "non-iso-underlying-currency" `Quick
            test_non_iso_underlying_currency;
          Alcotest.test_case "non-iso-fx-forward-legs" `Quick
            test_non_iso_fx_forward_legs;
          Alcotest.test_case "holding-currency-mismatch" `Quick
            test_holding_currency_mismatch;
          Alcotest.test_case "blank-holding-currency-accepted" `Quick
            test_blank_holding_currency_accepted;
          Alcotest.test_case "valid-matching-currencies" `Quick
            test_valid_matching_currencies;
          Alcotest.test_case "price-row-currency-mismatch" `Quick
            test_price_row_currency_mismatch;
          Alcotest.test_case "underlying-price-row-currency-mismatch" `Quick
            test_underlying_price_row_currency_mismatch;
          Alcotest.test_case "mini-v1-fixture" `Quick test_mini_v1_fixture;
        ] );
    ]

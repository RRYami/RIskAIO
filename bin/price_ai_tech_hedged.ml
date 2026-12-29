(** Price the AI Tech Hedged fixture with the real engine pricer.

    Loads a fixture directory (instruments/holdings/marketdata/manifest), builds
    the book and market state at the fixture as-of date and runs
    [Pricing.build_book], [Pricing.make_pricer] and [Pricing.base_values].

    With [--write] it updates [holdings.json], [holdings.csv] and
    [manifest.json] with the engine-computed option premiums, FX-forward MTM and
    the offsetting CASH-EUR balance, then reloads the written holdings and
    verifies every position's market_value_local (converted to EUR) matches the
    engine base value. *)

open Risk_core
open Risk_engine

let money_string x =
  if abs_float x < 5e-13 then "0.000000000000" else Printf.sprintf "%.12f" x

let term_float terms k =
  match List.assoc_opt k terms with
  | Some (`Float f) -> f
  | Some (`Int i) -> float_of_int i
  | Some (`String s) -> float_of_string (String.trim s)
  | _ -> failwith ("missing numeric term " ^ k)

let term_string terms k =
  match List.assoc_opt k terms with
  | Some (`String s) -> s
  | _ -> failwith ("missing string term " ^ k)

let find_inst instruments id =
  match List.assoc_opt id instruments with
  | Some i -> i
  | None -> failwith ("unknown instrument " ^ id)

let price_fixture holdings instruments bundle as_of =
  let state = Market.market_state bundle as_of in
  let book = Pricing.build_book holdings instruments state "EUR" None in
  let factors =
    Market.build_factors bundle ~equity_ids:(Pricing.equity_ids book)
      ~fx_ccys:(Pricing.currencies book) ~curve_ccys:(Pricing.curve_ids book)
      ~history_days:None
  in
  let pricer = Pricing.make_pricer book state factors in
  let v0 = Pricing.base_values pricer in
  (state, book, v0)

let read_json path = Yojson.Basic.from_file path

let write_file path text =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc text)

let sha256_file path =
  let cmd = "sha256sum " ^ Filename.quote path in
  let ic = Unix.open_process_in cmd in
  let line = input_line ic in
  let status = Unix.close_process_in ic in
  (match status with
  | Unix.WEXITED 0 -> ()
  | _ -> failwith ("sha256sum failed for " ^ path));
  match String.split_on_char ' ' line with
  | h :: _ -> h
  | [] -> failwith ("sha256sum empty output for " ^ path)

let set_assoc key value fields = (key, value) :: List.remove_assoc key fields

let holding_csv holdings_rows =
  let cols =
    [
      "instrument_id";
      "quantity";
      "market_value_local";
      "currency";
      "price";
      "raw_identifier";
      "raw_identifier_type";
    ]
  in
  let get row key =
    match row with
    | `Assoc fields -> (
        match List.assoc_opt key fields with
        | Some (`String s) -> s
        | Some v -> Yojson.Basic.to_string v
        | None -> "")
    | _ -> failwith "holding row is not an object"
  in
  let lines =
    String.concat "," cols
    :: List.map
         (fun row -> String.concat "," (List.map (get row) cols))
         holdings_rows
  in
  String.concat "\n" lines ^ "\n"

let () =
  let dir = ref "" and write = ref false in
  Arg.parse
    [
      ("--fixture", Arg.Set_string dir, "fixture directory");
      ("--write", Arg.Set write, "update holdings.json/csv and manifest.json");
    ]
    (fun _ -> ())
    "price_ai_tech_hedged --fixture DIR [--write]";
  if !dir = "" then (
    prerr_endline "price_ai_tech_hedged --fixture DIR [--write]";
    exit 2);
  let dir = !dir in
  let manifest = read_json (Filename.concat dir "manifest.json") in
  let as_of_s =
    match manifest with
    | `Assoc fields -> (
        match List.assoc_opt "as_of" fields with
        | Some (`String s) -> s
        | _ -> failwith "manifest.as_of missing")
    | _ -> failwith "manifest is not an object"
  in
  let as_of = Calendar.of_string as_of_s in
  let holdings_path = Filename.concat dir "holdings.json" in
  let holdings_json_raw = read_json holdings_path in
  let holdings = Holdings.holdings_of_yojson holdings_json_raw in
  let instruments =
    Refdata.instruments_of_file (Filename.concat dir "instruments.json")
  in
  let bundle =
    Marketdata.bundle_of_file (Filename.concat dir "marketdata.json")
  in
  let state, book, v0 = price_fixture holdings instruments bundle as_of in
  let usd_rate =
    match List.assoc_opt "USD" state.Market.fx with
    | Some r -> r
    | None -> failwith "no USD fx rate at as_of"
  in
  let rate_of_ccy ccy =
    if String.equal ccy "EUR" then 1.0
    else
      match List.assoc_opt ccy state.Market.fx with
      | Some r -> r
      | None -> failwith ("no fx rate for " ^ ccy)
  in
  let value_by_id = Hashtbl.create 32 in
  List.iter
    (fun (p : Pricing.position_info) ->
      Hashtbl.replace value_by_id p.instrument_id v0.(p.index))
    book.positions;
  (* Collect option/FX/cash analytics. *)
  let options = ref [] in
  let option_total_eur = ref 0.0 in
  let option_total_usd = ref 0.0 in
  let fx_forward_eur = ref 0.0 in
  let option_mvs = Hashtbl.create 8 in
  let option_prices = Hashtbl.create 8 in
  List.iter
    (fun (p : Pricing.position_info) ->
      let iid = p.instrument_id in
      let v_eur = v0.(p.index) in
      match p.inst_type with
      | Refdata.Listed_option ->
          let inst = find_inst instruments iid in
          let underlying = term_string inst.terms "underlying_instrument_id" in
          let multiplier = term_float inst.terms "multiplier" in
          let contracts = p.quantity *. multiplier in
          let v_usd = v_eur /. usd_rate in
          let per_unit_usd = v_usd /. contracts in
          let call_put = term_string inst.terms "call_put" in
          let style = term_string inst.terms "style" in
          let strike = term_float inst.terms "strike" in
          option_total_eur := !option_total_eur +. v_eur;
          option_total_usd := !option_total_usd +. v_usd;
          Hashtbl.replace option_mvs iid (money_string v_usd);
          Hashtbl.replace option_prices iid (money_string per_unit_usd);
          let obj =
            `Assoc
              [
                ("instrument_id", `String iid);
                ("underlying", `String underlying);
                ("call_put", `String call_put);
                ("style", `String style);
                ("strike", `Float strike);
                ("expiry", `String (term_string inst.terms "expiry"));
                ("quantity", `Float p.quantity);
                ("multiplier", `Float multiplier);
                ("per_unit_premium_usd", `String (money_string per_unit_usd));
                ("market_value_usd", `String (money_string v_usd));
                ("market_value_eur", `String (money_string v_eur));
              ]
          in
          options := (iid, obj) :: !options
      | Refdata.Fx_forward -> fx_forward_eur := v_eur
      | _ -> ())
    book.positions;
  let options = List.sort (fun (a, _) (b, _) -> String.compare a b) !options in
  let net_option_premium_eur = !option_total_eur in
  let cash_eur_balance = -.net_option_premium_eur in
  let nav_eur = Array.fold_left ( +. ) 0. v0 in
  let nav_after_cash =
    nav_eur +. cash_eur_balance
    -.
    match Hashtbl.find_opt value_by_id "CASH-EUR" with
    | Some v -> v
    | None -> 0.
  in
  (* Build the updated holdings JSON. *)
  let updated_holdings_json =
    match holdings_json_raw with
    | `List rows ->
        `List
          (List.map
             (fun row ->
               match row with
               | `Assoc fields ->
                   let iid =
                     match List.assoc_opt "instrument_id" fields with
                     | Some (`String s) -> s
                     | _ -> failwith "holding row missing instrument_id"
                   in
                   let updated =
                     if Hashtbl.mem option_mvs iid then
                       fields
                       |> set_assoc "market_value_local"
                            (`String (Hashtbl.find option_mvs iid))
                       |> set_assoc "price"
                            (`String (Hashtbl.find option_prices iid))
                     else if String.equal iid "FXFWD01" then
                       fields
                       |> set_assoc "market_value_local"
                            (`String (money_string !fx_forward_eur))
                     else if String.equal iid "CASH-EUR" then
                       fields
                       |> set_assoc "quantity"
                            (`String (money_string cash_eur_balance))
                       |> set_assoc "market_value_local"
                            (`String (money_string cash_eur_balance))
                     else fields
                   in
                   `Assoc updated
               | _ -> failwith "holding row is not an object")
             rows)
    | _ -> failwith "holdings.json is not an array"
  in
  let options_assoc = `Assoc (List.map (fun (k, v) -> (k, v)) options) in
  let pricing_json =
    `Assoc
      [
        ( "pricer",
          `String "Risk_engine.Pricing (build_book + make_pricer + base_values)"
        );
        ("as_of", `String as_of_s);
        ("base_currency", `String "EUR");
        ("usd_rate_to_eur", `String (money_string usd_rate));
        ("options", options_assoc);
        ("net_option_premium_usd", `String (money_string !option_total_usd));
        ("net_option_premium_eur", `String (money_string net_option_premium_eur));
        ("fx_forward_market_value_eur", `String (money_string !fx_forward_eur));
        ("cash_eur_balance", `String (money_string cash_eur_balance));
        ("nav_eur_before_cash_update", `String (money_string nav_after_cash));
        ("nav_eur", `String (money_string nav_after_cash));
      ]
  in
  if !write then (
    let holdings_text =
      Yojson.Basic.pretty_to_string updated_holdings_json ^ "\n"
    in
    write_file holdings_path holdings_text;
    let csv_path = Filename.concat dir "holdings.csv" in
    (match updated_holdings_json with
    | `List rows -> write_file csv_path (holding_csv rows)
    | _ -> failwith "updated holdings is not an array");
    (* Update manifest files hashes and engine_pricing. *)
    let manifest_updated =
      match manifest with
      | `Assoc fields ->
          let files_json =
            match List.assoc_opt "files" fields with
            | Some (`Assoc fs) ->
                let update_one name meta =
                  let rel =
                    if String.equal name "manifest.json" then None
                    else Some name
                  in
                  match rel with
                  | None -> (name, meta)
                  | Some rel ->
                      let path = Filename.concat dir rel in
                      let sha = sha256_file path in
                      let size =
                        let st = Unix.stat path in
                        st.Unix.st_size
                      in
                      let meta_fields =
                        match meta with
                        | `Assoc mf ->
                            mf
                            |> set_assoc "sha256" (`String sha)
                            |> set_assoc "bytes" (`Int size)
                        | _ -> [ ("sha256", `String sha); ("bytes", `Int size) ]
                      in
                      (name, `Assoc meta_fields)
                in
                let fs' =
                  List.map (fun (n, m) -> update_one n m) fs
                  |> List.sort (fun (a, _) (b, _) -> String.compare a b)
                in
                `Assoc fs'
            | _ -> failwith "manifest.files missing"
          in
          `Assoc
            (fields
            |> set_assoc "engine_pricing" pricing_json
            |> set_assoc "files" files_json)
      | _ -> failwith "manifest is not an object"
    in
    let manifest_text = Yojson.Basic.pretty_to_string manifest_updated ^ "\n" in
    write_file (Filename.concat dir "manifest.json") manifest_text);
  (* Verify written holdings through the engine, reloading from disk. *)
  let verify_holdings =
    if !write then Holdings.holdings_of_file holdings_path else holdings
  in
  let _, _, v_check = price_fixture verify_holdings instruments bundle as_of in
  let max_diff = ref 0.0 in
  let checked = ref 0 in
  List.iter
    (fun (h : Holdings.holding_row) ->
      let iid = h.instrument_id in
      match
        List.find_opt
          (fun (p : Pricing.position_info) -> p.instrument_id = iid)
          book.positions
      with
      | None -> failwith ("missing position for " ^ iid)
      | Some p ->
          let mv_eur =
            Money.float_of h.market_value_local *. rate_of_ccy h.currency
          in
          let eng = v_check.(p.index) in
          let diff = abs_float (mv_eur -. eng) in
          if diff > !max_diff then max_diff := diff;
          incr checked;
          let tol = 1e-6 *. Float.max 1.0 (abs_float eng) in
          if diff > tol then
            failwith
              (Printf.sprintf
                 "verification failed for %s: market_value_local*fx=%.12f, \
                  engine=%.12f (diff=%.3g)"
                 iid mv_eur eng diff))
    verify_holdings;
  let output =
    `Assoc
      [
        ( "pricer",
          `String "Risk_engine.Pricing (build_book + make_pricer + base_values)"
        );
        ("as_of", `String as_of_s);
        ("base_currency", `String "EUR");
        ("usd_rate_to_eur", `String (money_string usd_rate));
        ("options", options_assoc);
        ("net_option_premium_usd", `String (money_string !option_total_usd));
        ("net_option_premium_eur", `String (money_string net_option_premium_eur));
        ("fx_forward_mtm_eur", `String (money_string !fx_forward_eur));
        ("cash_eur_balance", `String (money_string cash_eur_balance));
        ("nav_eur", `String (money_string nav_after_cash));
        ("verified_holdings", `Int !checked);
        ("max_abs_eur_diff", `String (Printf.sprintf "%.3g" !max_diff));
        ("written", `Bool !write);
      ]
  in
  print_endline (Yojson.Basic.pretty_to_string output)

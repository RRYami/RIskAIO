(** Server-side portfolio run loader (RIS-28).

    Loads a portfolio and its settings, the latest dated position snapshot on or
    before [as_of], the visible reference instruments, market data cut off at
    [as_of], and resolves the layered run config:

    [Config.default] -> [Portfolio_settings.to_config] -> portfolio [run_config]
    partial -> request [config] partial -> final validation.

    Also builds the immutable input snapshot/hash, position and instrument
    snapshots and input metadata persisted on the run. *)

open Risk_core
open Risk_engine
open Lwt.Infix
open Caqti_request.Infix

let fail_wrap f =
  Lwt.bind f (function
    | Ok v -> Lwt.return v
    | Error e -> Lwt.fail_with ("db: " ^ Caqti.Error.show e))

type portfolio = {
  id : string;
  entity_id : string;
  base_currency : string;
  settings : Portfolio_settings.t;
  run_config : Yojson.Basic.t;
}

type snapshot = {
  positions_as_of : Calendar.date;
  holdings : Holdings.holding_row list;
  positions_json : Yojson.Basic.t list;
  instruments : (string * Refdata.instrument_record) list;
  instruments_json : Yojson.Basic.t list;
}

type loaded = {
  portfolio : portfolio;
  config : Config.run_config;
  inputs : Run.engine_inputs;
  portfolio_settings_json : Yojson.Basic.t;
  positions_json : Yojson.Basic.t list;
  instruments_json : Yojson.Basic.t list;
  input_metadata : Yojson.Basic.t;
  input_hash : string;
}

let portfolio_req =
  Caqti_type.(
    string
    ->? t7 string string string float string (option string) string)
    "SELECT entity_id, base_currency, var_horizons::text, confidence, \
     horizon_method, var_limit::text, run_config::text FROM portfolios WHERE \
     id = ?"

let positions_req =
  Caqti_type.(
    t5 string string string string string
    ->* t8 string string string string string (option string) string string)
    "WITH snapshot AS (SELECT max(as_of) AS d FROM portfolio_positions WHERE \
     entity_id = ? AND portfolio_id = ? AND as_of <= ?::date) SELECT \
     p.as_of::text, p.instrument_id, p.quantity::text, \
     p.market_value_local::text, p.currency, p.price::text, p.raw_identifier, \
     p.raw_identifier_type FROM portfolio_positions p JOIN snapshot s ON \
     p.as_of = s.d WHERE p.entity_id = ? AND p.portfolio_id = ? ORDER BY \
     p.instrument_id, p.share_class_id NULLS FIRST, p.id"

let instruments_req =
  Caqti_type.(
    string ->* t7 string string string string bool (option string) string)
    "SELECT instrument_id, \"type\"::text, currency, terms::text, overlay, \
     base_instrument_id, identifiers::text FROM instruments WHERE entity_id IS \
     NULL OR entity_id = ? ORDER BY instrument_id, (entity_id IS NULL), \
     entity_id"

let settings_of_row ~var_horizons_s ~confidence ~horizon_method ~var_limit_s =
  let var_limit =
    match var_limit_s with
    | None -> `Null
    | Some s -> Yojson.Basic.from_string s
  in
  let json =
    `Assoc
      [
        ("var_horizons", Yojson.Basic.from_string var_horizons_s);
        ("confidence", `Float confidence);
        ("horizon_method", `String horizon_method);
        ("var_limit", var_limit);
      ]
  in
  Portfolio_settings.of_yojson json

let load_portfolio (conn : Pg.t) ~portfolio_id =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.find_opt portfolio_req portfolio_id) >>= function
      | None -> Lwt.return_none
      | Some
          ( entity_id,
            base_currency,
            var_horizons_s,
            confidence,
            horizon_method,
            var_limit_s,
            run_config_s ) -> (
          try
            let settings =
              settings_of_row ~var_horizons_s ~confidence ~horizon_method
                ~var_limit_s
            in
            let run_config = Yojson.Basic.from_string run_config_s in
            Lwt.return_some
              {
                id = portfolio_id;
                entity_id;
                base_currency;
                settings;
                run_config;
              }
          with exn ->
            Lwt.fail
              (Failure
                 (Printf.sprintf "portfolio %s: invalid stored settings (%s)"
                    portfolio_id (Printexc.to_string exn)))))

let holding_to_json (h : Holdings.holding_row) =
  `Assoc
    [
      ("instrument_id", `String h.Holdings.instrument_id);
      ("quantity", `String (Money.to_string h.quantity));
      ("market_value_local", `String (Money.to_string h.market_value_local));
      ("currency", `String h.currency);
      ( "price",
        match h.price with
        | None -> `Null
        | Some p -> `String (Money.to_string p) );
      ("raw_identifier", `String h.raw_identifier);
      ("raw_identifier_type", `String h.raw_identifier_type);
    ]

let load_positions (conn : Pg.t) ~entity_id ~portfolio_id ~as_of =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      let as_of_s = Calendar.to_string as_of in
      fail_wrap
        (C.collect_list positions_req
           (entity_id, portfolio_id, as_of_s, entity_id, portfolio_id))
      >>= fun rows ->
      match rows with
      | [] -> Lwt.return_none
      | (positions_as_of_s, _, _, _, _, _, _, _) :: _ ->
          let positions_as_of = Calendar.of_string positions_as_of_s in
          let holdings, jsons =
            List.fold_left
              (fun (holdings, jsons)
                   ( _,
                     instrument_id,
                     quantity,
                     market_value_local,
                     currency,
                     price,
                     raw_identifier,
                     raw_identifier_type ) ->
                let price_json =
                  match price with None -> `Null | Some p -> `String p
                in
                let json =
                  `Assoc
                    [
                      ("instrument_id", `String instrument_id);
                      ("quantity", `String quantity);
                      ("market_value_local", `String market_value_local);
                      ("currency", `String currency);
                      ("price", price_json);
                      ("raw_identifier", `String raw_identifier);
                      ("raw_identifier_type", `String raw_identifier_type);
                    ]
                in
                let row = Holdings.row_of_yojson json in
                (row :: holdings, holding_to_json row :: jsons))
              ([], []) rows
          in
          Lwt.return_some
            {
              positions_as_of;
              holdings = List.rev holdings;
              positions_json = List.rev jsons;
              instruments = [];
              instruments_json = [];
            })

type instrument_entry = {
  instrument : Refdata.instrument_record;
  json : Yojson.Basic.t;
}

let load_instrument_entries (conn : Pg.t) ~entity_id =
  Pg.with_lock conn (fun () ->
      let module C = (val conn : Caqti_lwt.CONNECTION) in
      fail_wrap (C.collect_list instruments_req entity_id) >>= fun rows ->
      let seen = Hashtbl.create 32 in
      let entries =
        List.filter_map
          (fun (id, ty, currency, terms_s, overlay, base_id, identifiers_s) ->
            if Hashtbl.mem seen id then None
            else
              let json =
                `Assoc
                  [
                    ("instrument_id", `String id);
                    ("type", `String ty);
                    ("currency", `String currency);
                    ("terms", Yojson.Basic.from_string terms_s);
                    ("overlay", `Bool overlay);
                    ( "base_instrument_id",
                      match base_id with None -> `Null | Some s -> `String s );
                    ("identifiers", Yojson.Basic.from_string identifiers_s);
                  ]
              in
              let instrument = Refdata.instrument_record_of_yojson json in
              Hashtbl.replace seen id ();
              Some { instrument; json })
          rows
      in
      Lwt.return entries)

(** Select the instruments needed by the holdings, following one level of
    [underlying_instrument_id] (and recursively) for derivatives. *)
let select_instruments holdings entries =
  let by_id = Hashtbl.create 32 in
  List.iter
    (fun (e : instrument_entry) ->
      Hashtbl.replace by_id e.instrument.Refdata.instrument_id e)
    entries;
  let needed = Hashtbl.create 32 in
  let missing = ref [] in
  let rec visit id =
    if not (Hashtbl.mem needed id) then
      match Hashtbl.find_opt by_id id with
      | None -> missing := id :: !missing
      | Some e -> (
          Hashtbl.replace needed id ();
          match
            List.assoc_opt "underlying_instrument_id" e.instrument.Refdata.terms
          with
          | Some (`String u) -> visit (String.trim u)
          | _ -> ())
  in
  List.iter
    (fun (h : Holdings.holding_row) -> visit (String.trim h.instrument_id))
    holdings;
  if !missing <> [] then Error (List.rev !missing)
  else
    let selected =
      List.filter
        (fun (e : instrument_entry) ->
          Hashtbl.mem needed e.instrument.Refdata.instrument_id)
        entries
    in
    Ok selected

let combine_field prefix rel =
  if prefix = "" then rel else if rel = "" then prefix else prefix ^ "." ^ rel

type config_failure = { field : string; message : string }

let resolve_config ~settings ~run_config ~request_config =
  try
    let base = Portfolio_settings.to_config ~base:Config.default settings in
    let parse_step prefix base json =
      match Config.parse_partial_yojson ~base json with
      | Ok config -> Ok config
      | Error (e : Config.field_error) ->
          Error { field = combine_field prefix e.field; message = e.message }
    in
    match parse_step "portfolio.run_config" base run_config with
    | Error _ as e -> e
    | Ok after_portfolio -> (
        match
          match request_config with
          | None -> Ok after_portfolio
          | Some j -> parse_step "config" after_portfolio j
        with
        | Error _ as e -> e
        | Ok effective -> (
            match Config.validate_with_fields effective with
            | Ok () -> Ok effective
            | Error (e : Config.field_error) ->
                Error
                  {
                    field = combine_field "config" e.field;
                    message = e.message;
                  }))
  with Invalid_argument m | Failure m ->
    Error { field = "portfolio_settings"; message = m }

let json_hash j =
  "md5:" ^ Digest.to_hex (Digest.string (Yojson.Basic.to_string j))

let bundle_hash (b : Marketdata.bundle) =
  let buf = Buffer.create 4096 in
  let add s =
    Buffer.add_string buf s;
    Buffer.add_char buf '\x1f'
  in
  let add_date d = add (Calendar.to_string d) in
  List.iter
    (fun (r : Marketdata.price_row) ->
      add "P";
      add r.instrument_id;
      add_date r.date;
      add (Money.to_string r.close);
      add r.currency)
    b.prices;
  List.iter
    (fun (r : Marketdata.fx_row) ->
      add "F";
      add_date r.date;
      add r.currency;
      add (Money.to_string r.rate_to_eur))
    b.fx;
  List.iter
    (fun (r : Marketdata.curve_row) ->
      add "C";
      add_date r.date;
      add r.curve_id;
      add r.tenor;
      add (Printf.sprintf "%.17g" r.tenor_years);
      add (Printf.sprintf "%.17g" r.zero_rate))
    b.curves;
  List.iter
    (fun (r : Marketdata.vol_row) ->
      add "V";
      add r.instrument_id;
      add (Printf.sprintf "%.17g" r.atm_vol_30d))
    b.vols;
  List.iter
    (fun (r : Marketdata.spread_row) ->
      add "S";
      add r.instrument_id;
      add (Printf.sprintf "%.17g" r.spread))
    b.spreads;
  List.iter
    (fun (r : Marketdata.dividend_row) ->
      add "D";
      add r.instrument_id;
      add (Printf.sprintf "%.17g" r.dividend_yield))
    b.dividends;
  "md5:" ^ Digest.to_hex (Digest.string (Buffer.contents buf))

let input_metadata ~portfolio ~as_of ~snapshot ~bundle ~config ~positions_hash
    ~instruments_hash =
  let as_of_s = Calendar.to_string as_of in
  let market_hash = bundle_hash bundle in
  let market_data =
    `Assoc
      [
        ("cutoff", `String as_of_s);
        ("prices", `Int (List.length bundle.Marketdata.prices));
        ("fx", `Int (List.length bundle.Marketdata.fx));
        ("curves", `Int (List.length bundle.Marketdata.curves));
        ("vols", `Int (List.length bundle.Marketdata.vols));
        ("spreads", `Int (List.length bundle.Marketdata.spreads));
        ("dividends", `Int (List.length bundle.Marketdata.dividends));
        ( "undated_snapshots",
          `List [ `String "vols"; `String "spreads"; `String "dividends" ] );
        ("hash", `String market_hash);
      ]
  in
  let config_json = Config.to_yojson config in
  let config_hash = json_hash config_json in
  let input_hash =
    "md5:"
    ^ Digest.to_hex
        (Digest.string
           (String.concat "|"
              [
                as_of_s;
                portfolio.base_currency;
                positions_hash;
                instruments_hash;
                market_hash;
                config_hash;
              ]))
  in
  ( input_hash,
    `Assoc
      [
        ("source", `String "postgres");
        ("entity_id", `String portfolio.entity_id);
        ("portfolio_id", `String portfolio.id);
        ("as_of", `String as_of_s);
        ("base_currency", `String portfolio.base_currency);
        ( "positions_as_of",
          `String (Calendar.to_string snapshot.positions_as_of) );
        ("positions_count", `Int (List.length snapshot.holdings));
        ("instruments_count", `Int (List.length snapshot.instruments));
        ("market_data", market_data);
        ("positions_hash", `String positions_hash);
        ("instruments_hash", `String instruments_hash);
        ("config_hash", `String config_hash);
        ("input_hash", `String input_hash);
      ] )

let load (conn : Pg.t) ?entity_id ~portfolio_id ~as_of ~request_config () =
  load_portfolio conn ~portfolio_id >>= fun portfolio_opt ->
  match portfolio_opt with
  | None ->
      Lwt.return_error
        (Errors.not_found ~field:"id" ("no such portfolio: " ^ portfolio_id))
  | Some portfolio -> (
      let entity_matches =
        match entity_id with
        | None -> true
        | Some expected -> String.equal expected portfolio.entity_id
      in
      if not entity_matches then
        Lwt.return_error
          (Errors.not_found ~field:"id" ("no such portfolio: " ^ portfolio_id))
      else
        let entity_id = portfolio.entity_id in
        match
          resolve_config ~settings:portfolio.settings
            ~run_config:portfolio.run_config ~request_config
        with
        | Error e ->
            Lwt.return_error (Errors.validation ~field:e.field e.message)
        | Ok config -> (
          load_positions conn ~entity_id ~portfolio_id ~as_of >>= function
          | None ->
              Lwt.return_error
                (Errors.validation ~field:"holdings"
                   (Printf.sprintf
                      "portfolio %s has no position snapshot on or before %s"
                      portfolio_id (Calendar.to_string as_of)))
          | Some positions -> (
              load_instrument_entries conn ~entity_id >>= fun entries ->
              match select_instruments positions.holdings entries with
              | Error missing ->
                  Lwt.return_error
                    (Errors.validation ~field:"instruments"
                       ("missing reference instruments: "
                      ^ String.concat ", " missing))
              | Ok selected -> (
                  Lwt.catch
                    (fun () ->
                      Market_pg.load_bundle ~as_of conn >|= fun bundle ->
                      Ok bundle)
                    (function
                      | Invalid_argument m when m = "db: curve grid is empty" ->
                          Lwt.return_error
                            (Errors.validation ~field:"marketdata"
                               (Printf.sprintf
                                  "market-data bundle has no as-of data for \
                                   %s; as_of must match a market date exactly"
                                  (Calendar.to_string as_of)))
                      | Invalid_argument m ->
                          Lwt.return_error
                            (Errors.validation ~field:"marketdata" m)
                      | exn -> Lwt.fail exn)
                  >>= function
                  | Error e -> Lwt.return_error e
                  | Ok bundle -> (
                      let market_check =
                        try
                          let _ = Market.market_state bundle as_of in
                          Ok ()
                        with Market.Market_data_error m ->
                          Error (Errors.validation ~field:"marketdata" m)
                      in
                      match market_check with
                      | Error e -> Lwt.return_error e
                      | Ok () ->
                          let instruments =
                            List.map
                              (fun (e : instrument_entry) ->
                                ( e.instrument.Refdata.instrument_id,
                                  e.instrument ))
                              selected
                          in
                          let instruments_json =
                            List.map
                              (fun (e : instrument_entry) -> e.json)
                              selected
                          in
                          let snapshot =
                            {
                              positions_as_of = positions.positions_as_of;
                              holdings = positions.holdings;
                              positions_json = positions.positions_json;
                              instruments;
                              instruments_json;
                            }
                          in
                          let inputs : Run.engine_inputs =
                            {
                              holdings = snapshot.holdings;
                              instruments = snapshot.instruments;
                              bundle;
                              as_of;
                              base_currency = portfolio.base_currency;
                              row_portfolios = None;
                              surf_fits = [];
                            }
                          in
                          let positions_hash =
                            json_hash (`List snapshot.positions_json)
                          in
                          let instruments_hash =
                            json_hash (`List snapshot.instruments_json)
                          in
                          let input_hash, input_metadata =
                            input_metadata ~portfolio ~as_of ~snapshot ~bundle
                              ~config ~positions_hash ~instruments_hash
                          in
                          Lwt.return_ok
                            {
                              portfolio;
                              config;
                              inputs;
                              portfolio_settings_json =
                                Portfolio_settings.to_yojson portfolio.settings;
                              positions_json = snapshot.positions_json;
                              instruments_json = snapshot.instruments_json;
                              input_metadata;
                              input_hash;
                            })))))

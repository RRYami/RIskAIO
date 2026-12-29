(** RIS-23 live-DB check: the seeded market data loads through
    {!Risk_api.Market_pg.load_bundle} and preserves the Gold curve identities
    ([GOV:EA:EUR], [GOV:EA_AAA:EUR]) without legacy SWAP aliases.

    Gated on [DATABASE_URL] so the normal unit suite passes without a database.
    Run after `make db-seed-demo`: [DATABASE_URL=... dune runtest]. *)

open Risk_core

let failf fmt = Printf.ksprintf (fun s -> raise (Failure s)) fmt

let test_market_pg_load_bundle () =
  match Sys.getenv_opt "DATABASE_URL" with
  | None | Some "" -> Alcotest.skip ()
  | Some url -> (
      let open Lwt.Infix in
      let bundle =
        Lwt_main.run
          ( Risk_api.Pg.connect (String.trim url) >>= fun conn ->
            Risk_api.Market_pg.load_bundle conn )
      in
      let prices = bundle.Marketdata.prices in
      let fx = bundle.Marketdata.fx in
      let curves = bundle.Marketdata.curves in
      let vols = bundle.Marketdata.vols in
      let spreads = bundle.Marketdata.spreads in
      let dividends = bundle.Marketdata.dividends in
      if prices = [] then failf "seeded bundle has no prices";
      if fx = [] then failf "seeded bundle has no fx";
      if curves = [] then failf "seeded bundle has no curves";
      if vols = [] then failf "seeded bundle has no vols";
      if spreads = [] then failf "seeded bundle has no spreads";
      if dividends = [] then failf "seeded bundle has no dividends";
      (try Risk_db.Db.check_curve_grid curves
       with Invalid_argument msg ->
         failf "seeded curve grid check failed: %s" msg);
      let curve_ids =
        List.map (fun (r : Marketdata.curve_row) -> r.curve_id) curves
        |> List.sort_uniq String.compare
      in
      List.iter
        (fun id ->
          if not (List.mem id curve_ids) then
            failf "seeded bundle missing curve %s (present: %s)" id
              (String.concat ", " curve_ids))
        [ "GOV:EA:EUR"; "GOV:EA_AAA:EUR" ];
      List.iter
        (fun id ->
          if List.mem id curve_ids then
            failf "seeded bundle contains forbidden curve alias %s" id)
        [ "SWAP:EUR"; "SWAP:USD"; "SWAP:GBP" ];
      let latest =
        List.fold_left
          (fun acc (r : Marketdata.curve_row) ->
            match acc with
            | None -> Some r.date
            | Some d ->
                if Calendar.compare r.date d > 0 then Some r.date else acc)
          None curves
      in
      match latest with
      | None -> failf "seeded bundle has no latest curve date"
      | Some d ->
          let on_latest =
            curves
            |> List.filter (fun (r : Marketdata.curve_row) ->
                   Calendar.equal r.date d)
            |> List.map (fun (r : Marketdata.curve_row) -> r.curve_id)
            |> List.sort_uniq String.compare
          in
          List.iter
            (fun id ->
              if not (List.mem id on_latest) then
                failf "seeded bundle missing %s on latest curve date %s" id
                  (Calendar.to_string d))
            [ "GOV:EA:EUR"; "GOV:EA_AAA:EUR" ])

let () =
  Alcotest.run "risk-ai-ris23-portfolio-seed"
    [
      ( "db",
        [
          Alcotest.test_case "market-pg-load-bundle" `Quick
            test_market_pg_load_bundle;
        ] );
    ]

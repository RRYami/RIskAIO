(** Curve-name resolution policy (RIS-11, version CP1).

    True curve identities only: government bonds resolve to their own
    [GOV:<country>:<ccy>] curve (with explicit EUR/USD proxy fallbacks),
    derivatives resolve to a risk-free proxy, and corporate credit targets may
    use a configured benchmark before falling back to the risk-free chain. Never
    alias ECB [G_N_A] as [SWAP:EUR] or [GOV:DE:EUR], and never treat par yields
    as zero rates. *)

let policy_version = "CP1"

type role = Gov_bond_curve | Risk_free_proxy | Corp_credit_benchmark

type config = {
  credit_benchmarks : (string * string list) list;
      (** Optional per-currency corporate credit benchmark curve ids tried
          before the risk-free fallback — e.g. ICE BofA family curves
          ("BAMLC...") once ingested into Gold. *)
}

let default_config = { credit_benchmarks = [] }

(** Curve-id sanitiser: ':' is the IR-factor separator, so strip it from
    free-text issuers/ratings/countries. *)
let sanitize s =
  String.map (fun c -> if c = ':' then '-' else c) (String.trim s)

let dedup_preserve_order xs =
  let seen = Hashtbl.create (max 4 (List.length xs)) in
  List.filter
    (fun x ->
      if Hashtbl.mem seen x then false
      else (
        Hashtbl.replace seen x ();
        true))
    xs

let risk_free_proxy_candidates ~ccy =
  match ccy with
  | "EUR" -> [ "SWAP:EUR"; "EUR"; "GOV:EA_AAA:EUR"; "GOV:EA:EUR" ]
  | "USD" -> [ "SWAP:USD"; "USD"; "GOV:US:USD" ]
  | _ -> [ "SWAP:" ^ ccy; ccy ]

let gov_bond_candidates ~ccy ~country =
  let c = sanitize country in
  match ccy with
  | "EUR" -> [ "GOV:" ^ c ^ ":EUR"; "GOV:EA:EUR" ]
  | "USD" -> [ "GOV:" ^ c ^ ":USD"; "GOV:US:USD" ]
  | _ -> [ "GOV:" ^ c ^ ":" ^ ccy ]

let candidates ?(config = default_config) role ~ccy ~country ~rating =
  ignore rating;
  let ccy = String.trim ccy in
  let raw =
    match role with
    | Gov_bond_curve -> gov_bond_candidates ~ccy ~country
    | Risk_free_proxy -> risk_free_proxy_candidates ~ccy
    | Corp_credit_benchmark ->
        let benchmarks =
          match List.assoc_opt ccy config.credit_benchmarks with
          | Some l -> l
          | None -> []
        in
        benchmarks @ risk_free_proxy_candidates ~ccy
  in
  dedup_preserve_order raw

(** First candidate present in the association-list table, or [None].
    Deterministic and never returns an id absent from [table]. *)
let resolve table candidates =
  let rec go = function
    | [] -> None
    | c :: rest -> (
        match List.assoc_opt c table with Some _ -> Some c | None -> go rest)
  in
  go candidates

let format_missing ~role_label ~ccy ~candidates =
  Printf.sprintf "no %s curve for %s (tried %s)" role_label ccy
    (String.concat ", " candidates)

let curve_table_of_ids ids =
  List.map (fun id -> (id, ())) ids
  |> List.sort_uniq (fun (a, _) (b, _) -> String.compare a b)

(** Resolve the D4 credit benchmark for credit curve id [cid] from the curve
    membership set [curve_table], returning the error payload for the caller's
    exception. *)
let resolve_credit_benchmark ?(config = default_config) curve_table cid =
  match String.rindex_opt cid ':' with
  | None -> Error (`Bad_curve cid)
  | Some i -> (
      let ccy = String.sub cid (i + 1) (String.length cid - i - 1) in
      let candidates =
        candidates ~config Corp_credit_benchmark ~ccy ~country:"" ~rating:""
      in
      match resolve curve_table candidates with
      | Some id -> Ok id
      | None -> Error (`Missing_benchmark (ccy, candidates)))

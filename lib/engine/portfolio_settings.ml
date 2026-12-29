(** RIS-27 portfolio-settings adapter.

    Pure mapping from the RIS-23 portfolio settings shape to
    {!Config.run_config}. The RIS-23 persistence tables live outside this
    module; callers (RIS-28 / the run service) load a portfolio row and pass it
    here. Field names follow the RIS-23 issue:

    - [var_horizons] -> [config.horizons]
    - [horizon_method] -> [config.horizon_method] ([sqrt_h] / [overlapping])
    - [confidence] -> [config.confidences] (singleton) and
      [config.component_confidence]
    - [var_limit] [@type amount|pct_nav] -> [config.var_limit]

    TODO(RIS-23/RIS-28): replace this JSON adapter with direct construction from
    the Postgres [portfolios] row once the portfolio tables land. Keep the
    record field names and the [to_config] validation as the contract. *)

open Yojson.Basic.Util

type t = {
  var_horizons : int list;
  confidence : float;
  horizon_method : Config.horizon_method;
  var_limit : Config.var_limit option;
}

let of_yojson j =
  {
    var_horizons = j |> member "var_horizons" |> to_list |> List.map to_int;
    confidence =
      (match j |> member "confidence" with
      | `Null -> List.hd Config.default.confidences
      | v -> Config.number_of_json v);
    horizon_method =
      (match j |> member "horizon_method" with
      | `Null -> Config.Sqrt_h
      | v -> v |> to_string |> Config.horizon_method_of_string);
    var_limit =
      (match j |> member "var_limit" with
      | `Null -> None
      | v -> Some (Config.var_limit_of_yojson v));
  }

let to_yojson (ps : t) =
  let fields =
    [
      ("var_horizons", `List (List.map (fun h -> `Int h) ps.var_horizons));
      ("confidence", `Float ps.confidence);
      ( "horizon_method",
        `String (Config.horizon_method_to_string ps.horizon_method) );
    ]
  in
  let fields =
    match ps.var_limit with
    | None -> fields
    | Some l -> fields @ [ ("var_limit", Config.var_limit_to_yojson l) ]
  in
  `Assoc fields

(** Pure mapping used by RIS-28. Rejects invalid horizon lists and limits whose
    horizon/confidence are not in the computed set. *)
let to_config ?(base = Config.default) (ps : t) : Config.run_config =
  Config.validate_horizons ps.var_horizons;
  if not (0.5 < ps.confidence && ps.confidence < 1.0) then
    invalid_arg "confidence must be in (0.5, 1)";
  let cfg =
    {
      base with
      Config.horizons = ps.var_horizons;
      confidences = [ ps.confidence ];
      component_confidence = ps.confidence;
      horizon_method = ps.horizon_method;
      var_limit = ps.var_limit;
    }
  in
  Config.validate_var_limit cfg;
  cfg

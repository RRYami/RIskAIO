(** Day-count conventions (decision D8).

    One calendar-time year fraction per instrument path. [Act_365] is the
    default and only convention implemented today. The variant, registry and
    [year_fraction] match are the extensibility seam: [Act_360], [Act_Act],
    [Thirty_360] and [Bus_252] will be added later as constructors, registry
    rows (accepted aliases -> canonical value) and match branches. *)

type convention = Act_365

let default_convention = Act_365

(** Accepted aliases -> canonical convention. Canonical names are printed by
    {!string_of_convention}. *)
let convention_registry : (string list * convention) list =
  [ ([ "ACT/365"; "Act/365"; "act_365"; "actual/365" ], Act_365) ]

let accepted_conventions =
  List.concat_map (fun (aliases, _) -> aliases) convention_registry

(** Parse a convention name from the registry; unknown strings raise
    [Invalid_argument] listing the accepted aliases (never guessed). *)
let convention_of_string s =
  match
    List.find_opt
      (fun (aliases, _) -> List.exists (String.equal s) aliases)
      convention_registry
  with
  | Some (_, c) -> c
  | None ->
      invalid_arg
        (Printf.sprintf "day_count: unknown convention %S (accepted names: %s)"
           s
           (String.concat ", " accepted_conventions))

(** Canonical name. *)
let string_of_convention = function Act_365 -> "ACT/365"

(** Signed year fraction between two calendar dates. Callers floor at zero where
    a remaining-time quantity is required. *)
let year_fraction ?(convention = default_convention) (start : Calendar.date)
    (end_ : Calendar.date) : float =
  match convention with
  | Act_365 ->
      float_of_int (Calendar.to_ordinal end_ - Calendar.to_ordinal start)
      /. 365.

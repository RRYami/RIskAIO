(** CORS middleware (RIS-25).

    The allowlist is a list of exact origins ([scheme://host[:port]]). An empty
    allowlist disables cross-origin access: no [Access-Control-Allow-Origin]
    header is emitted and no wildcard or credentialed cookies are used.
    Configuration comes from [CORS_ALLOWED_ORIGINS] (comma-separated) and/or the
    [--cors-origin] flag on the API worker. Invalid entries are rejected at
    startup. *)

type t = string list

let empty : t = []
let env_var = "CORS_ALLOWED_ORIGINS"
let allowed_methods = "GET, POST, PUT, PATCH, DELETE, OPTIONS"
let allowed_headers = "Content-Type, Authorization, Idempotency-Key"
let max_age = "600"
let allowed_origins (t : t) = t

let is_valid_origin s =
  let bad_char c = c = '*' || c = ' ' || c = '\t' || c = '\r' || c = '\n' in
  s <> ""
  && (not (String.exists bad_char s))
  &&
  try
    let u = Uri.of_string s in
    match
      ( Uri.scheme u,
        Uri.host u,
        Uri.userinfo u,
        Uri.path u,
        Uri.query u,
        Uri.fragment u )
    with
    | Some (("http" | "https") as _scheme), Some host, None, "", [], None ->
        host <> ""
    | _ -> false
  with _ -> false

let of_list origins =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | raw :: rest ->
        let origin = String.trim raw in
        if origin = "" then Error "empty CORS origin"
        else if not (is_valid_origin origin) then
          Error (Printf.sprintf "invalid CORS origin %S" origin)
        else if List.mem origin acc then loop acc rest
        else loop (origin :: acc) rest
  in
  loop [] origins

let of_string s =
  let s = String.trim s in
  if s = "" then Ok [] else of_list (String.split_on_char ',' s)

let of_env ?(get = Sys.getenv_opt) () =
  match get env_var with None -> Ok [] | Some s -> of_string s

let is_allowed cors origin = List.mem origin cors
let request_origin req = Cohttp.Header.get (Cohttp.Request.headers req) "origin"

let add_allow_headers cors req headers =
  if cors = [] then headers
  else
    let headers = Cohttp.Header.replace headers "vary" "Origin" in
    match request_origin req with
    | Some origin when is_allowed cors origin ->
        Cohttp.Header.replace headers "access-control-allow-origin" origin
    | _ -> headers

let preflight cors req =
  let headers = Cohttp.Header.init () in
  let headers =
    Cohttp.Header.add headers "access-control-allow-methods" allowed_methods
  in
  let headers =
    Cohttp.Header.add headers "access-control-allow-headers" allowed_headers
  in
  let headers = Cohttp.Header.add headers "access-control-max-age" max_age in
  let headers = add_allow_headers cors req headers in
  Cohttp_lwt_unix.Server.respond_string ~headers ~status:`No_content ~body:"" ()

let apply cors req handler =
  let open Lwt.Infix in
  match Cohttp.Request.meth req with
  | `OPTIONS -> preflight cors req
  | _ ->
      handler () >>= fun (resp, body) ->
      let headers = add_allow_headers cors req (Cohttp.Response.headers resp) in
      Lwt.return ({ resp with headers }, body)

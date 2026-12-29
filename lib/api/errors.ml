(** Structured HTTP errors (RIS-24).

    Every error response has the same JSON shape:
    {v {"error":{"code":"validation","message":"...","field":"config.method"}} v}
    [field] is always present; use [""] when an error is not tied to one field. *)

type t = {
  status : Cohttp.Code.status_code;
  code : string;
  message : string;
  field : string;
}

let make ?(status = `Bad_request) ?(code = "validation") ?(field = "") message =
  { status; code; message; field }

let to_yojson e =
  `Assoc
    [
      ( "error",
        `Assoc
          [
            ("code", `String e.code);
            ("message", `String e.message);
            ("field", `String e.field);
          ] );
    ]

let respond e =
  let headers = Cohttp.Header.init_with "content-type" "application/json" in
  Cohttp_lwt_unix.Server.respond_string ~headers ~status:e.status
    ~body:(Yojson.Basic.to_string (to_yojson e)) ()

let validation ?(status = `Bad_request) ?(field = "") message =
  make ~status ~code:"validation" ~field message

let not_found ?(field = "") message =
  make ~status:`Not_found ~code:"not_found" ~field message

let internal ?(field = "") message =
  make ~status:`Internal_server_error ~code:"internal" ~field message

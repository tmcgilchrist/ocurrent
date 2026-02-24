module Server = Cohttp_eio.Server
module Path = Cohttp.Path

let string_of_timestamp time =
  let { Unix.tm_year; tm_mon; tm_mday; tm_hour; tm_min; tm_sec; _ } = time in
  Fmt.str "%04d-%02d-%02d %02d:%02d:%02d" (tm_year + 1900) (tm_mon + 1) tm_mday tm_hour tm_min tm_sec

(* Add security headers to prevent clickjacking attacks *)
let add_security_headers headers =
  let headers = Cohttp.Header.add headers "X-Frame-Options" "DENY" in
  let headers = Cohttp.Header.add headers "Content-Security-Policy" "frame-ancestors 'none'" in
  headers

(* cohttp-eio doesn't provide respond_redirect, respond_not_found, respond_error
   convenience functions. Define them here. *)

let respond_redirect ?(headers = Cohttp.Header.init ()) ~uri () =
  let headers = Cohttp.Header.add headers "Location" (Uri.to_string uri) in
  Server.respond_string ~headers ~status:`Found ~body:"" ()

let respond_not_found () =
  Server.respond_string ~status:`Not_found ~body:"Not found" ()

let respond_error ?(headers = Cohttp.Header.init ()) ~status ~body () =
  Server.respond_string ~headers ~status ~body ()

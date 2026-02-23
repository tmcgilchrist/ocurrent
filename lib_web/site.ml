(** Inlined session management, replacing the external session / session-cohttp-lwt
    packages which are incompatible with mirage-crypto >= 1.0. *)
module Sess = struct
  type backend = Sqlite_session.t

  type t =
    { key : string
    ; mutable value : string
    ; mutable expiry_period : int64
    ; mutable modified : bool
    }

  let generate ?expiry backend value =
    let expiry =
      match expiry with
      | None -> Sqlite_session.default_period backend
      | Some expiry -> expiry
    in
    let key = Sqlite_session.generate ~expiry ~value backend in
    Lwt.return { value; key; expiry_period = expiry; modified = true }

  let clear backend session =
    Sqlite_session.clear backend session.key;
    session.value <- "";
    session.expiry_period <- 0L;
    session.modified <- true;
    Lwt.return_unit

  let of_key backend key =
    match Sqlite_session.get backend key with
    | Ok (value, expiry_period) ->
      Lwt.return_ok { value; key; expiry_period; modified = false }
    | Error err ->
      Lwt.return_error err

  let of_header backend cookie_key header =
    let cookies = Cohttp.Cookie.Cookie_hdr.extract header in
    match List.assoc_opt cookie_key cookies with
    | Some key ->
      let open Lwt.Infix in
      of_key backend key >|= (function
        | Ok session -> Ok (Some session)
        | Error err -> Error err)
    | None ->
      Lwt.return_ok None

  let of_header_or_create ?expiry backend cookie_key default header =
    let open Lwt.Infix in
    of_header backend cookie_key header >>= function
    | Ok (Some session) -> Lwt.return session
    | _ -> generate ?expiry backend default

  let to_cookie_hdrs ?(discard=false) ?path ?domain ?secure ?http_only cookie_key session =
    if session.modified then
      let cookie = cookie_key, session.key in
      let expiration =
        if discard then `Session
        else `Max_age session.expiry_period
      in
      let hdr, value =
        Cohttp.Cookie.(Set_cookie_hdr.serialize
          (Set_cookie_hdr.make ~expiration ?path ?domain ?secure ?http_only cookie))
      in
      [(hdr, value); ("vary", "cookie")]
    else
      [("vary", "cookie")]
end

class type ['site] raw = object
  method get_raw : 'site -> Cohttp.Request.t -> (Cohttp.Response.t * Cohttp_lwt.Body.t) Lwt.t
  method post_raw : 'site -> Cohttp.Request.t -> Cohttp_lwt.Body.t -> (Cohttp.Response.t * Cohttp_lwt.Body.t) Lwt.t
  method nav_link : string option
end

type t = {
  name : string;
  authn : (csrf:string -> Uri.t) option;
  has_role : User.t option -> Role.t -> bool;
  secure_cookies : bool;
  http_only: bool;
  session_backend : Sess.backend;
  router : t raw Routes.router;
  nav_links : (string * string) list;   (* Label, path *)
  refresh_pipeline : int option;
}

class type raw_resource = [t] raw

let allow_all _ _ = true

let v ?(name="OCurrent") ?authn ?(secure_cookies=false) ?(http_only=false) ?refresh_pipeline ~has_role routes =
  let db = Lazy.force Current.Db.v in
  let router = Routes.one_of routes in
  let nav_links = routes |> List.filter_map (fun route ->
      let target = Fmt.to_to_string Routes.pp_route route in
      if String.contains target ':' then None else (
        let resource =
          match Routes.match' router ~target with
          | Routes.FullMatch v -> v
          | MatchWithTrailingSlash v -> v
          | NoMatch -> failwith "No match found"
        in
        Option.map (fun label -> (label, target)) resource#nav_link
      )
    ) in
  { name; authn; has_role; secure_cookies; http_only; session_backend = Sqlite_session.create db;
    router; nav_links; refresh_pipeline }

let () = Mirage_crypto_rng_unix.use_default ()

let forbidden (ctx : Context.t) =
  match ctx.site.authn, ctx.user with
  | None, _          (* Site doesn't allow logins! *)
  | _, Some _ ->     (* User is already logged in. *)
    Context.respond_error ctx `Forbidden "Permission denied"
  | Some login_uri, None ->
    let uri = login_uri ~csrf:(Context.csrf ctx) in
    Context.respond_ok ctx Tyxml.Html.[
        txt "Permission denied - you need to ";
        a ~a:[a_href (Uri.to_string uri)] [ txt "log in" ]
    ]

let body_to_string (body : Cohttp_eio.Body.t) =
  let buf = Buffer.create 4096 in
  let rec read_all flow =
    let chunk = Cstruct.create 4096 in
    match Eio.Flow.single_read flow chunk with
    | n ->
      Buffer.add_string buf (Cstruct.to_string ~len:n chunk);
      read_all flow
    | exception End_of_file -> Buffer.contents buf
  in
  read_all body

class virtual t = object (self : #Site.raw_resource)
  val can_get : Role.t = `Admin
  val can_post : Role.t = `Admin

  method private get ctx =
    Context.respond_error ctx `Bad_request "Bad method"

  method private post ctx (_ : string) =
    Context.respond_error ctx `Bad_request "Bad method"

  method private post_multipart ctx (_ : string Multipart_form.elt list) =
    Context.respond_error ctx `Bad_request "Bad method"

  method get_raw site request =
    let ctx = Context.of_request ~site request in
    if Context.has_role ctx can_get then self#get ctx
    else forbidden ctx

  method post_raw site request body =
    let ctx = Context.of_request ~site request in
    if Context.has_role ctx can_post then (
      match Cohttp.(Header.get (Request.headers request)) "Content-Type" with
      | None -> Context.respond_error ctx `Bad_request "Unset Content-Type on POST request"
      | Some content_type ->
        match Multipart_form.Content_type.of_string (content_type ^ "\r\n") with
        | Error (`Msg e) -> Context.respond_error ctx `Bad_request e
        | Ok ({ty = `Multipart; subty = `Iana_token "form-data"; _} as content_type) ->
          let body_str = body_to_string body in
          (match Multipart_form.of_string_to_tree body_str content_type with
           | Error (`Msg e) -> Context.respond_error ctx `Bad_request e
           | Ok multipart ->
             let multipart = Multipart_form.flatten multipart in
             let csrf, others = List.partition (fun {Multipart_form.header; _} ->
                                    match Multipart_form.Header.content_disposition header with
                                    | Some header -> Multipart_form.Content_disposition.name header = Some "csrf"
                                    | _ -> false) multipart in
             match csrf with
             | [got] when got.Multipart_form.body = Context.csrf ctx ->
               self#post_multipart ctx others
             | _ -> Context.respond_error ctx `Bad_request "Bad CSRF token")
        | Ok _ ->
          let body = body_to_string body in
          let data = Uri.query_of_encoded body in
          match List.assoc_opt "csrf" data |> Option.value ~default:[] with
          | [got] when got = Context.csrf ctx ->
            self#post ctx body
          | _ -> Context.respond_error ctx `Bad_request "Bad CSRF token"
    ) else (
      forbidden ctx
    )

  method nav_link = None
end

let render_logged_out ctx =
  Context.respond_ok ctx Tyxml.Html.[ txt "You are now logged out" ]

let logout = object
  method get_raw site request =
    let ctx = Context.of_request ~site request in
    Context.respond_error ctx `Bad_request "Use a POST to log out"

  method post_raw site request body =
    let ctx = Context.of_request ~site request in
    if ctx.user = None then render_logged_out ctx
    else (
      let body = body_to_string body in
      let data = Uri.query_of_encoded body in
      match List.assoc_opt "csrf" data |> Option.value ~default:[] with
      | [got] when got = Context.csrf ctx ->
        Site.Sess.clear site.session_backend ctx.session;
        render_logged_out { ctx with user = None }
      | _ -> Context.respond_error ctx `Bad_request "Bad CSRF token"
    )

  method nav_link = None
end

(* Serve a static asset from an OCaml string, with a cache of one day
   (by default). *)
let static ~content_type ?(max_age=86400) body = object
  inherit t

  val! can_get = `Viewer

  method! private get _ctx =
    let headers =
      Cohttp.Header.of_list [
          ("Content-Type", content_type);
          ("Cache-Control", Printf.sprintf "public, max-age=%d" max_age);
        ]
      |> Utils.add_security_headers
    in
    Utils.Server.respond_string ~status:`OK ~headers ~body ()
  end

(* Serve a static asset from a resource embedded with ocaml-crunch,
   with a cache of one day (by default). *)
let crunch ?content_type ?(max_age=86400) _ = object
  inherit t

  val! can_get = `Viewer

  method! private get ctx =
    let path = Context.uri ctx |> Uri.path in
    match Static.read path with
    | None -> Utils.respond_not_found ()
    | Some body ->
      let content_type = Option.value ~default:(Magic_mime.lookup path) content_type in
      let headers =
        Cohttp.Header.of_list [
            ("Content-Type", content_type);
            ("Cache-Control", Printf.sprintf "public, max-age=%d" max_age);
          ]
        |> Utils.add_security_headers
      in
      Utils.Server.respond_string ~status:`OK ~headers ~body ()
end

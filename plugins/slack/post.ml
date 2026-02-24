type t = Uri.t

let id = "slack-post"

module Key = Current.String
module Value = Current.String
module Outcome = Current.Unit

let https uri socket =
  let host =
    Uri.host uri
    |> Option.map (fun h -> Domain_name.(host_exn (of_string_exn h)))
  in
  let authenticator = match Ca_certs.authenticator () with
    | Ok a -> a
    | Error (`Msg m) -> failwith m
  in
  let tls_config = match Tls.Config.client ~authenticator () with
    | Ok c -> c
    | Error (`Msg m) -> failwith m
  in
  Tls_eio.client_of_flow tls_config ?host socket

let publish t job _key message =
  Current.Job.start job ~level:Current.Level.Above_average;
  let headers = Cohttp.Header.of_list [
      "Content-type", "application/json";
    ]
  in
  let body = `Assoc [
      "text", `String message;
    ]
    |> Yojson.to_string
    |> Cohttp_eio.Body.of_string
  in
  let net = Current.Eio_env.net () in
  let client = Cohttp_eio.Client.make ~https:(Some https) net in
  Eio.Switch.run @@ fun sw ->
  let resp, _body = Cohttp_eio.Client.post client ~sw ~headers ~body t in
  match Http.Response.status resp with
  | `OK -> Ok ()
  | err ->
     Fmt.error_msg "Slack post failed: %s" (Cohttp.Code.string_of_status err)


let pp f (key, value) = Fmt.pf f "Post %s: %s" key value

let auto_cancel = false

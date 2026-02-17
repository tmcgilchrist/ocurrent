open Current.Syntax

module Metrics = struct
  open Prometheus

  let namespace = "ocurrent"
  let subsystem = "github"

  let repositories_total =
    let help = "Total number of active repositories" in
    Gauge.v_label ~label_name:"account" ~help ~namespace ~subsystem "repositories_total"
end

type repository_metadata = {
  archived : bool;
}

type t = {
  iid : int;
  account : string;
  api : Api.t;
  repos : (Api.Repo.t * repository_metadata) list Current.Monitor.t;
}

let installation_repositories_cond = Eio.Condition.create ()

let input_installation_repositories_webhook () = Eio.Condition.broadcast installation_repositories_cond

let pp f t = Fmt.string f t.account

let account t = t.account

let compare a b = compare a.iid b.iid

let list_repositories_endpoint = Uri.of_string "https://api.github.com/installation/repositories"

let next headers =
  headers
  |> Cohttp.Header.get_links
  |> List.find_opt (fun (link : Cohttp.Link.t) ->
      List.exists (fun r -> r = Cohttp.Link.Rel.next) link.arc.relation
    )
  |> Option.map (fun link -> link.Cohttp.Link.target)

(* Internal Lwt function — called within Lwt_eio.run_lwt *)
let list_repositories_lwt ~api ~token ~account =
  let open Lwt.Infix in
  let headers = Cohttp.Header.init_with "Authorization" ("bearer " ^ token) in
  let headers = Cohttp.Header.add headers "accept" "application/vnd.github.machine-man-preview+json" in
  let rec aux uri =
    Log.debug (fun f -> f "Get repositories for %S from %a" account Uri.pp uri);
    Cohttp_lwt_unix.Client.get ~headers uri >>= fun (resp, body) ->
    Cohttp_lwt.Body.to_string body >>= fun body ->
    match Cohttp.Response.status resp with
    | `OK ->
      let json = Yojson.Safe.from_string body in
      Log.debug (fun f -> f "@[<v2>Got response:@,%a@]" Yojson.Safe.pp json);
      let open Yojson.Safe.Util in
      let repos =
        json
        |> member "repositories"
        |> to_list
        |> List.map (fun r ->
            let name = r |> member "name" |> to_string in
            let archived = r |> member "archived" |> to_bool in
            let metadata = { archived } in
            (api, Repo_id.{ owner = account; name }), metadata
          )
      in
      begin match next (Cohttp.Response.headers resp) with
        | None -> Lwt.return repos
        | Some target ->
          aux target >|= fun next_repos ->
          repos @ next_repos
      end
    | err -> Fmt.failwith "@[<v2>Error accessing GitHub installation API at %a: %s@,%s@]"
               Uri.pp uri
               (Cohttp.Code.string_of_status err)
               body
  in
  aux list_repositories_endpoint >|= fun repos ->
  Prometheus.Gauge.set (Metrics.repositories_total account) (float_of_int (List.length repos));
  repos

let list_repositories ~api ~token ~account =
  Lwt_eio.run_lwt (fun () -> list_repositories_lwt ~api ~token ~account)

let v ~iid ~account ~api =
  let read () =
    match Api.get_token api with
    | Error (`Msg m) -> failwith m
    | Ok token ->
      begin try
        Ok (list_repositories ~api ~token ~account)
      with ex ->
        Log.warn (fun f -> f "Error reading GitHub installations (will retry in 30s): %a" Fmt.exn ex);
        !Current.Job.sleep 30.0;
        Ok (list_repositories ~api ~token ~account)
      end
  in
  let watch refresh =
    let cond = installation_repositories_cond in
    let cancelled = ref false in
    Current.Eio_env.fork_background (fun () ->
      while not !cancelled do
        Eio.Condition.await_no_mutex cond;
        if not !cancelled then
          refresh ()
      done
    );
    fun () -> cancelled := true; Eio.Condition.broadcast cond
  in
  let pp f = Fmt.string f account in
  let repos = Current.Monitor.create ~read ~watch ~pp in
  { iid; account; api; repos }

let api t = t.api

let repositories ?(include_archived=false) t =
  Current.component "list repos" |>
  let> t = t in
  let process =
    if include_archived then List.map fst
    else
      List.filter_map (function
          | _, { archived = true } -> None
          | repo, { archived = false } -> Some repo
        )
  in
  Current.Monitor.get t.repos
  |> Current.Primitive.map_result (Result.map process)

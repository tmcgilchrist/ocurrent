(** Local instantiation of the Gitlab API client.
    Replaces the [gitlab-unix] package which is incompatible with tls >= 1.0.
    This can be removed once gitlab-unix is updated for tls 2.x. *)

include Gitlab_core.Make(struct
  let debug =
    match Sys.getenv_opt "GITLAB_DEBUG" with Some _ -> true | None -> false
  let gitlab_uri =
    match Sys.getenv_opt "GITLAB_URL" with
    | Some uri -> uri
    | None -> "https://gitlab.com"
end)(struct
  let now = Unix.gettimeofday
  let sleep = Lwt_unix.sleep
end)(Cohttp_lwt_unix.Client)

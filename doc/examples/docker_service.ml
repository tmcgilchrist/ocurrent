(* Usage: docker_service.exe --service NAME SOURCE

   Given a local Git repository SOURCE containing a Dockerfile, build the
   docker image whenever the Git repository changes, and at least once a week
   (in case the base image has changed). If this results in a new image, update
   service NAME (which must already exist; use "docker service create" first).

   e.g.

   $ docker service create --name my-service -p 9000:80 nginx
   $ dune exec -- ./doc/examples/docker_service.exe --service=my-service /src/service
*)

let program_name = "docker_service"

module Git = Current_git
module Docker = Current_docker.Default

let () = Prometheus_unix.Logging.init ()

let weekly = Current_cache.Schedule.v ~valid_for:(Duration.of_day 7) ()

(* Run "docker build" on the latest commit in Git repository [repo]
   at least once a week, and redeploy [service] on changes. *)
let pipeline ~repo ~service () =
  let src = Git.Local.head_commit repo in
  let image = Docker.build ~schedule:weekly ~pull:true (`Git src) in
  Docker.service ~name:service ~image ()

let main config mode service repo =
  let repo = Git.Local.v (Fpath.v repo) in
  let engine = Current.Engine.create ~config (pipeline ~repo ~service) in
  let site = Current_web.Site.(v ~has_role:allow_all) ~name:program_name (Current_web.routes engine) in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Current.Eio_env.eio_sw := Some sw;
  Current.Eio_env.eio_net := Some (Eio.Stdenv.net env);
  Lwt_eio.with_event_loop ~clock:(Eio.Stdenv.clock env) @@ fun _ ->
  Eio.Fiber.fork ~sw (fun () -> Current.Engine.thread engine);
  Current_web.run ~sw ~net:(Eio.Stdenv.net env) ~mode site |> ignore

(* Command-line parsing *)

open Cmdliner

let service =
  Arg.required @@
  Arg.opt Arg.(some string) None @@
  Arg.info
    ~doc:"The name of the Docker service to update."
    ~docv:"NAME"
    ["service"]

let repo =
  Arg.value @@
  Arg.pos 0 Arg.dir (Sys.getcwd ()) @@
  Arg.info
    ~doc:"The directory containing the .git subdirectory."
    ~docv:"DIR"
    []

let cmd =
  let doc = "Keep a Docker SwarmKit service up-to-date." in
  let info = Cmd.info program_name ~doc in
  Cmd.v info Term.(const main $ Current.Config.cmdliner $ Current_web.cmdliner $ service $ repo)

let () = exit @@ Cmd.eval cmd

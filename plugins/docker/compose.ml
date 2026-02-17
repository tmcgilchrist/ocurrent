type t = { pull : bool }

let id = "docker-compose"

module Key = struct
  type t = {
    name : string;
    docker_context : string option;
  } [@@deriving to_yojson]

  let digest t = Yojson.Safe.to_string (to_yojson t)
end

module Value = struct
  type t = {
    contents: string;
  }

  let digest { contents } =
    Yojson.Safe.to_string @@ `Assoc [
      "contents", `String contents
    ]
end

module Outcome = Current.Unit

let cmd args { Key.docker_context; name } =
  Cmd.compose ~docker_context (["-f"; "/dev/stdin"; "-p"; name ] @ args)

let cmd_pull = cmd ["pull"]

let cmd_update = cmd ["up"; "-d"]

let publish { pull } job key {Value.contents} =
  Current.Job.start job ~level:Current.Level.Dangerous;
  if pull then (
    match Current.Process.exec ~stdin:contents ~cancellable:true ~job (cmd_pull key) with
    | Error _ as e -> e
    | Ok () -> Current.Process.exec ~stdin:contents ~cancellable:true ~job (cmd_update key)
  ) else
    Current.Process.exec ~stdin:contents ~cancellable:true ~job (cmd_update key)

let pp f (key, { Value.contents }) =
  Fmt.pf f "%a@.@[%a@]" Cmd.pp (cmd_update key) Fmt.string contents

let auto_cancel = false

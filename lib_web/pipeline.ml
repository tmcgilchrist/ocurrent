let render_svg ctx a =
  let uri = Context.uri ctx in
  let env = Uri.query uri |> List.filter_map (function
      | (_, []) -> None
      | (k, v :: _) -> Some (k, v)
    ) in
  let old_query = Uri.query uri in
  let collapse_link ~k ~v =
      let query = (k, [v]) :: List.remove_assoc k old_query in
      Some (Uri.make ~path:"/" ~query () |> Uri.to_string)
  and job_info { Current.Metadata.job_id; update } =
    let url = job_id |> Option.map (fun id -> Fmt.str "/job/%s" id) in
    update, url
  in
  let dotfile = Fmt.to_to_string (Current.Analysis.pp_dot ~env ~collapse_link ~job_info) a in
  (* Run dot subprocess using Unix.create_process + Eio_unix.run_in_systhread,
     matching the pattern used in lib/process.ml *)
  let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
  let stdout_r, stdout_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process "dot" [| "dot"; "-Tsvg" |]
      stdin_r stdout_w Unix.stderr
  in
  Unix.close stdin_r;
  Unix.close stdout_w;
  let (svg, status) = Eio_unix.run_in_systhread (fun () ->
    (* Write dotfile to stdin, then close *)
    let len = String.length dotfile in
    let rec write_all off =
      if off < len then begin
        let n = Unix.write_substring stdin_w dotfile off (len - off) in
        write_all (off + n)
      end
    in
    write_all 0;
    Unix.close stdin_w;
    (* Read all stdout *)
    let buf = Buffer.create 4096 in
    let tmp = Bytes.create 4096 in
    let rec read_all () =
      let n = Unix.read stdout_r tmp 0 4096 in
      if n > 0 then (
        Buffer.add_subbytes buf tmp 0 n;
        read_all ()
      )
    in
    read_all ();
    Unix.close stdout_r;
    let _, status = Unix.waitpid [] pid in
    (Buffer.contents buf, status)
  ) in
  match status with
  | Unix.WEXITED 0 -> Ok svg
  | Unix.WEXITED i -> Fmt.error_msg "dot failed (exit status %d) - is graphviz installed?" i
  | Unix.WSTOPPED i
  | Unix.WSIGNALED i -> Fmt.error_msg "dot crashed (signal %d)" i

let r ~engine = object
  inherit Resource.t

  val! can_get = `Viewer

  method! private get ctx =
    render_svg ctx (Current.Engine.pipeline engine) |> function
    | Ok body ->
      let headers = Cohttp.Header.init_with "Content-Type" "image/svg+xml" in
      Utils.Server.respond_string ~status:`OK ~headers ~body ()
    | Error (`Msg msg) ->
      Context.respond_error ctx `Internal_server_error msg
end

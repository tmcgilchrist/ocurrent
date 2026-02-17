let () =
  Random.self_init ()

let pp_args =
  let sep = Fmt.(const string) " " in
  Fmt.(array ~sep (quote string))

type command = string * string array

let pp_cmd f = function
  | "", args -> pp_args f args
  | bin, args -> Fmt.pf f "(%S, %a)" bin pp_args args

let check_status pp_cmd cmd = function
  | Unix.WEXITED 0 -> Ok ()
  | Unix.WEXITED 127 ->
      let cmd_name =
        match cmd with
        | "", args ->
            if Array.length args > 0 then Some (Array.get args 0) else None
        | p, _ -> Some p
      in
      if Option.is_some cmd_name then
        Fmt.error_msg "%t exited with status %d. Is %s installed?" pp_cmd 127
          (Option.get cmd_name)
      else Fmt.error_msg "%t exited with status %d" pp_cmd 127
  | Unix.WEXITED x -> Fmt.error_msg "%t exited with status %d" pp_cmd x
  | Unix.WSIGNALED x -> Fmt.error_msg "%t failed with signal %a" pp_cmd Fmt.Dump.signal x
  | Unix.WSTOPPED x -> Fmt.error_msg "%t stopped with signal %a" pp_cmd Fmt.Dump.signal x

let make_tmp_dir ?(prefix = "tmp-") ?(mode = 0o700) parent =
  let rec mktmp = function
    | 0 -> Fmt.failwith "Failed to generate temporary directory name!"
    | n -> (
      let tmppath =
        Printf.sprintf "%s/%s%x" parent prefix (Random.int 0x3fffffff)
      in
      try
        Unix.mkdir tmppath mode;
        tmppath
      with Unix.Unix_error (Unix.EEXIST, _, _) ->
        Log.warn (fun f -> f "Temporary directory %s already exists!" tmppath);
        mktmp (n - 1) )
  in
  mktmp 10

let rec rm_f_tree root =
  let info = Unix.lstat root in
  match info.Unix.st_kind with
  | Unix.S_REG | Unix.S_LNK | Unix.S_BLK | Unix.S_CHR | Unix.S_SOCK
  | Unix.S_FIFO ->
    Unix.unlink root
  | Unix.S_DIR ->
    Unix.chmod root 0o700;
    let entries = Sys.readdir root in
    Array.iter (fun leaf ->
      if leaf <> "." && leaf <> ".." then
        rm_f_tree (Filename.concat root leaf)
    ) entries;
    Unix.rmdir root

let with_tmpdir ?prefix fn =
  let tmpdir = make_tmp_dir ?prefix ~mode:0o700 (Filename.get_temp_dir_name ()) in
  Fun.protect
    ~finally:(fun () -> rm_f_tree tmpdir)
    (fun () -> fn (Fpath.v tmpdir))

let pp_command pp_cmd cmd f = Fmt.pf f "Command %a" pp_cmd cmd

(* Read all data from a Unix fd, returning it as a string. Blocking. *)
let read_all_fd fd =
  let buf = Buffer.create 4096 in
  let tmp = Bytes.create 4096 in
  let rec loop () =
    let n = Unix.read fd tmp 0 4096 in
    if n > 0 then (
      Buffer.add_subbytes buf tmp 0 n;
      loop ()
    )
  in
  loop ();
  Buffer.contents buf

(* Write data to a Unix fd, then close it. Returns Ok/Error. Blocking. *)
let send_to_fd fd data =
  try
    if data <> "" then begin
      let len = String.length data in
      let rec write_all off =
        if off < len then begin
          let n = Unix.write_substring fd data off (len - off) in
          write_all (off + n)
        end
      in
      write_all 0
    end;
    Unix.close fd;
    Ok ()
  with exn ->
    (try Unix.close fd with _ -> ());
    Error (`Msg (Printexc.to_string exn))

(* Run a process and capture its output. We use Eio_unix.run_in_systhread
   for the blocking I/O to avoid blocking the EIO scheduler. *)
let exec ?cwd ?(stdin="") ?(pp_cmd = pp_cmd) ?pp_error_command ?env ~cancellable ~job (cmd : command) =
  let (bin, args) = cmd in
  let prog = if bin = "" then args.(0) else bin in
  let pp_error_command = Option.value pp_error_command ~default:(pp_command pp_cmd cmd) in
  Log.info (fun f -> f "Exec: @[%a@]" pp_cmd cmd);
  Job.log job "Exec: @[%a@]" pp_cmd cmd;
  (* Set up pipes *)
  let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
  let stdout_r, stdout_w = Unix.pipe ~cloexec:true () in
  (* Change directory if needed *)
  let saved_cwd = Option.map (fun _ -> Unix.getcwd ()) cwd in
  Option.iter (fun d -> Unix.chdir (Fpath.to_string d)) cwd;
  let pid =
    try
      let p = Unix.create_process_env prog args
        (Option.value env ~default:(Unix.environment ()))
        stdin_r stdout_w stdout_w in
      Option.iter Unix.chdir saved_cwd;
      p
    with exn ->
      Option.iter Unix.chdir saved_cwd;
      raise exn
  in
  Unix.close stdin_r;
  Unix.close stdout_w;
  (* Set up cancellation *)
  if cancellable then
    Job.on_cancel job (fun reason ->
        Log.info (fun f -> f "Cancelling %a (%s)" pp_cmd cmd reason);
        (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ())
      )
  else
    Switch.add_hook_or_exec job.Job.switch (fun () ->
        (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ())
      );
  (* Run blocking I/O in a system thread *)
  let (stdin_result, output, status) = Eio_unix.run_in_systhread (fun () ->
    let stdin_result = send_to_fd stdin_w stdin in
    let output = read_all_fd stdout_r in
    Unix.close stdout_r;
    let _, status = Unix.waitpid [] pid in
    (stdin_result, output, status)
  ) in
  (* Write output to job log *)
  if output <> "" then Job.write job output;
  match check_status pp_error_command cmd status with
  | Ok () -> stdin_result
  | Error _ as e -> e

let check_output ?cwd ?(stdin="") ?(pp_cmd = pp_cmd) ?pp_error_command ?env ~cancellable ~job (cmd : command) =
  let (bin, args) = cmd in
  let prog = if bin = "" then args.(0) else bin in
  let pp_error_command = Option.value pp_error_command ~default:(pp_command pp_cmd cmd) in
  Log.info (fun f -> f "Exec: @[%a@]" pp_cmd cmd);
  Job.log job "Exec: @[%a@]" pp_cmd cmd;
  (* Set up pipes *)
  let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
  let stdout_r, stdout_w = Unix.pipe ~cloexec:true () in
  let stderr_r, stderr_w = Unix.pipe ~cloexec:true () in
  let saved_cwd = Option.map (fun _ -> Unix.getcwd ()) cwd in
  Option.iter (fun d -> Unix.chdir (Fpath.to_string d)) cwd;
  let pid =
    try
      let p = Unix.create_process_env prog args
        (Option.value env ~default:(Unix.environment ()))
        stdin_r stdout_w stderr_w in
      Option.iter Unix.chdir saved_cwd;
      p
    with exn ->
      Option.iter Unix.chdir saved_cwd;
      raise exn
  in
  Unix.close stdin_r;
  Unix.close stdout_w;
  Unix.close stderr_w;
  (* Set up cancellation *)
  if cancellable then
    Job.on_cancel job (fun reason ->
        Log.info (fun f -> f "Cancelling %a (%s)" pp_cmd cmd reason);
        (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ())
      )
  else
    Switch.add_hook_or_exec job.Job.switch (fun () ->
        (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ())
      );
  (* Run blocking I/O in a system thread *)
  let (stdin_result, stdout_data, stderr_data, status) = Eio_unix.run_in_systhread (fun () ->
    let stdin_result = send_to_fd stdin_w stdin in
    let stderr_data = read_all_fd stderr_r in
    Unix.close stderr_r;
    let stdout_data = read_all_fd stdout_r in
    Unix.close stdout_r;
    let _, status = Unix.waitpid [] pid in
    (stdin_result, stdout_data, stderr_data, status)
  ) in
  (* Write stderr to job log *)
  if stderr_data <> "" then Job.write job stderr_data;
  match check_status pp_error_command cmd status with
  | Error _ as e -> e
  | Ok () ->
    match stdin_result with
    | Error _ as e -> e
    | Ok () -> Ok stdout_data

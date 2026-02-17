module Metrics = struct
  open Prometheus

  let namespace = "ocurrent"
  let subsystem = "core"

  let active_jobs =
    let help = "Number of ready or running job" in
    Gauge.v ~help ~namespace ~subsystem "active_jobs"
end

module Map = Map.Make(String)

(* For unit-tests — delegated to Eio_env to break Config/Job cycle *)
let timestamp = Eio_env.timestamp
let sleep = Eio_env.sleep

(* Fork a background fiber with error handling *)
let fork_background = Eio_env.fork_background

type cancel_hook = string -> unit

type t = {
  switch : Switch.t;
  config : Config.t;
  id : string;
  priority : Pool.priority;
  start_time : float Eio.Promise.t;
  set_start_time : float Eio.Promise.u;
  mutable path : Fpath.t option;
  log_cond : Eio.Condition.t;          (* Fires whenever log data is written, or log is closed. *)
  explicit_confirm : unit Eio.Promise.t;
  set_explicit_confirm : unit Eio.Promise.u;
  mutable cancel_hooks : [ `Hooks of cancel_hook list ref | `Cancelled of string ];
  mutable waiting_for_confirmation : bool;
}

let jobs = ref Map.empty

let temp_file ~dir ~prefix ~suffix =
  let path = Filename.temp_file ~temp_dir:(Fpath.to_string dir) prefix suffix in
  Fpath.v path

let write t msg =
  match t.path with
  | None -> Log.err (fun f -> f "Job.write(%s, %S) called on closed job" t.id msg)
  | Some path ->
    let ch = open_out_gen [Open_wronly; Open_append] 0o600 (Fpath.to_string path) in
    Fun.protect ~finally:(fun () -> close_out ch) (fun () ->
      output_string ch msg;
      flush ch;
    );
    Eio.Condition.broadcast t.log_cond

let log t fmt =
  let { Unix.tm_year; tm_mon; tm_mday; tm_hour; tm_min; tm_sec; _ } =
    !timestamp () |> Unix.gmtime in
  let fmt = "%04d-%02d-%02d %02d:%02d.%02d: @[" ^^ fmt ^^ "@]@." in
  Fmt.kstr (write t) fmt
    (tm_year + 1900) (tm_mon + 1) tm_mday
    tm_hour tm_min tm_sec

let id t = t.id

let jobs_dir = lazy (Disk_store.state_dir "job")

let log_path job_id =
  let open Astring in
  let jobs_dir = Lazy.force jobs_dir in
  match String.cuts ~sep:"/" job_id with
  | [date; file] when
      not (String.is_prefix ~affix:"." date) &&
      not (String.is_prefix ~affix:"." file) ->
    let path = Fpath.(jobs_dir / date / (file ^ ".log")) in
    begin match Bos.OS.File.exists path with
      | Ok true -> Ok path
      | Ok false -> Fmt.error_msg "Job log %a does not exist" Fpath.pp path
      | Error _ as e -> e
    end
  | _ -> Fmt.error_msg "Invalid job ID %S" job_id

let id_of_path path =
  match Fpath.split_base path with
  | parent_dir, leaf ->
    Fpath.(base parent_dir // leaf |> segs) |> String.concat "/" |> Filename.chop_extension

let run_cancel_hooks ~reason hooks =
  let hooks_list = !hooks in
  hooks := [];
  List.iter (fun fn -> fn reason) hooks_list

let cancel t reason =
  match t.cancel_hooks with
  | `Cancelled r2 ->
    log t "cancel(%S): already cancelled (%S)!" reason r2
  | `Hooks hooks ->
    t.cancel_hooks <- `Cancelled reason;
    log t "Cancelling: %s" reason;
    (try run_cancel_hooks ~reason hooks
     with
     | Unix.Unix_error(Unix.EPERM, "kill", _) ->
       log t "cancel(%S, %S): permission denied when killing child process (job has used sudo?)" (id t) reason
     | ex ->
       Fmt.failwith "Uncaught exception from cancel hook for %S: %a" (id t) Fmt.exn ex)

let create ?(priority=`Low) ~switch ~label ~config () =
  if not (Switch.is_on switch) then Fmt.failwith "Switch %a is not on! (%s)" Switch.pp switch label;
  let jobs_dir = Lazy.force jobs_dir in
  let time = !timestamp () |> Unix.gmtime in
  let date =
    let { Unix.tm_year; tm_mon; tm_mday; _ } = time in
    Fmt.str "%04d-%02d-%02d" (tm_year + 1900) (tm_mon + 1) tm_mday
  in
  let date_dir = Fpath.(jobs_dir / date) in
  match Bos.OS.Dir.create date_dir with
  | Error (`Msg m) -> failwith m
  | Ok (_ : bool) ->
    let prefix =
      let { Unix.tm_hour; tm_min; tm_sec; _ } = time in
      Fmt.str "%02d%02d%02d-%s-" tm_hour tm_min tm_sec label
    in
    let path = temp_file ~dir:date_dir ~prefix ~suffix:".log" in
    Log.info (fun f -> f "Created new log file at@ %a" Fpath.pp path);
    let id = id_of_path path in
    let start_time, set_start_time = Eio.Promise.create () in
    let log_cond = Eio.Condition.create () in
    let explicit_confirm, set_explicit_confirm = Eio.Promise.create () in
    let cancel_hooks = `Hooks (ref []) in
    let t = { switch; id; path = Some path; start_time; set_start_time; config; log_cond; cancel_hooks;
              explicit_confirm; set_explicit_confirm; waiting_for_confirmation = false; priority } in
    jobs := Map.add id t !jobs;
    Prometheus.Gauge.inc_one Metrics.active_jobs;
    Switch.add_hook_or_fail switch (fun () ->
        begin match t.cancel_hooks with
          | `Hooks hooks ->
            let reason = "Job complete" in
            t.cancel_hooks <- `Cancelled reason;
            run_cancel_hooks ~reason hooks
          | `Cancelled _ -> ()
        end;
        t.path <- None;
        jobs := Map.remove id !jobs;
        Prometheus.Gauge.dec_one Metrics.active_jobs;
        Eio.Condition.broadcast t.log_cond
      );
    t

let pp_id = Fmt.string

let is_running t = Eio.Promise.is_resolved t.start_time

let on_cancel t fn =
  match t.cancel_hooks with
  | `Cancelled reason -> fn reason
  | `Hooks hooks ->
    hooks := fn :: !hooks

let with_handler t ~on_cancel fn =
  match t.cancel_hooks with
  | `Cancelled reason ->
    on_cancel reason;
    fn ()
  | `Hooks hooks ->
    hooks := on_cancel :: !hooks;
    Fun.protect fn
      ~finally:(fun () ->
        hooks := List.filter (fun h -> h != on_cancel) !hooks
      )

let use_pool ?(priority=`Low) ~switch t pool =
  let acquire, cancel = Pool.get ~priority ~switch pool in
  on_cancel t (fun _ -> cancel ());
  acquire ()

let no_pool =
  Pool.of_fn ~label:"no pool" (fun ~priority:_ ~switch:_ -> (fun () -> ()), (fun () -> ()))

let confirm t ~pool level =
  t.waiting_for_confirmation <- true;
  Eio.Fiber.first
    (fun () ->
      Config.confirmed level t.config;
      t.waiting_for_confirmation <- false)
    (fun () ->
      Eio.Promise.await t.explicit_confirm;
      t.waiting_for_confirmation <- false);
  (* Check if cancelled during confirmation wait *)
  (match t.cancel_hooks with
   | `Cancelled reason -> failwith (Fmt.str "Cancelled during confirmation: %s" reason)
   | `Hooks _ -> ());
  use_pool t ~priority:t.priority ~switch:t.switch pool

let pp_duration f d =
  let d = Duration.to_f d in
  if d > 120.0 then Fmt.pf f "%.1f minutes" (d /. 60.)
  else if d > 2.0 then Fmt.pf f "%.1f seconds" d
  else Fmt.pf f "%f seconds" d

let start_with ?timeout ~pool ~level t =
  let resource = confirm t ~pool level in
  if is_running t then (
    Log.warn (fun f -> f "start called, but job %s is already running!" t.id);
    Fmt.failwith "Job.start called twice!"
  );
  Eio.Promise.resolve t.set_start_time (!timestamp ());
  timeout |> Option.iter (fun duration ->
      fork_background (fun () ->
          !sleep (Duration.to_f duration);
          match t.cancel_hooks with
          | `Cancelled _ -> ()
          | `Hooks _ -> cancel t (Fmt.str "Timeout (%a)" pp_duration duration)
        )
    );
  resource

let start ?timeout ?(pool=no_pool) ~level t =
  start_with ?timeout ~pool ~level t

let start_time t = t.start_time

let wait_for_log_data t =
  (* Wait for the next broadcast on log_cond.
     We use a simple promise-based approach. *)
  let p, r = Eio.Promise.create () in
  fork_background (fun () ->
    Eio.Condition.await_no_mutex t.log_cond;
    Eio.Promise.resolve r ()
  );
  p

let lookup_running id = Map.find_opt id !jobs

let is_waiting_for_confirmation t = t.waiting_for_confirmation

let approve_early_start t =
  if not (Eio.Promise.is_resolved t.explicit_confirm) then
    Eio.Promise.resolve t.set_explicit_confirm ()

let cancelled_state t =
  match t.cancel_hooks with
  | `Cancelled reason -> Error (`Msg reason)
  | `Hooks _ -> Ok ()

let jobs () = !jobs

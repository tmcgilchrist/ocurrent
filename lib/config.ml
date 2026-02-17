type t = {
  mutable confirm : Level.t option;
  level_cond : Eio.Condition.t;
  level_mutex : Eio.Mutex.t;
}

let set_confirm t level =
  Log.info (fun f -> f "Confirmation threshold is now %a" (Fmt.Dump.option Level.pp) level);
  Eio.Mutex.use_rw ~protect:false t.level_mutex (fun () ->
    t.confirm <- level;
    Eio.Condition.broadcast t.level_cond
  )

let get_confirm t = t.confirm

(* If the level isn't changed manually within [duration], remove limiter. *)
let slow_start_thread t duration =
  let result = Eio.Fiber.first
    (fun () -> !Eio_env.sleep (Duration.to_f duration); `Timeout)
    (fun () ->
       Eio.Mutex.use_rw ~protect:false t.level_mutex (fun () ->
         Eio.Condition.await t.level_cond t.level_mutex
       );
       `Changed
    )
  in
  if result = `Timeout then (
    Log.info (fun f -> f "Slow start period over; removing limiter");
    set_confirm t None
  )

let v ?auto_release ?confirm () =
  let level_cond = Eio.Condition.create () in
  let level_mutex = Eio.Mutex.create () in
  let t = { confirm; level_cond; level_mutex } in
  Option.iter (fun duration ->
    Eio_env.fork_background (fun () -> slow_start_thread t duration)
  ) auto_release;
  t

let default = v ()

let active_config : t option Current_incr.var = Current_incr.var None

let now = Current_incr.of_var active_config

let confirmed l t =
  Eio.Mutex.use_rw ~protect:false t.level_mutex (fun () ->
    let needs_confirm () =
      match t.confirm with
      | Some threshold when Level.compare l threshold >= 0 -> true
      | _ -> false
    in
    while needs_confirm () do
      Eio.Condition.await t.level_cond t.level_mutex
    done
  )

open Cmdliner

let cmdliner_confirm =
  let levels = List.map (fun l -> Level.to_string l, Some l) Level.values in
  let enum = ("none", None) :: levels in
  let doc =
    Fmt.str
      "Confirm before starting operations at or above this level (%s)."
      (Arg.doc_alts_enum enum)
  in
  Arg.opt (Arg.enum enum) None @@
  Arg.info ~doc ["confirm"]

let auto_release =
  Arg.value @@
  Arg.(opt (some int)) None @@
  Arg.info
    ~doc:"Remove confirm threshold after this many seconds from start-up."
    ~docv:"SEC"
    ["confirm-auto-release"]

let cmdliner =
  let make auto_release confirm =
    let auto_release = Option.map Duration.of_sec auto_release in
    v ?auto_release ?confirm () in
  Term.(const make $ auto_release $ Arg.value cmdliner_confirm)

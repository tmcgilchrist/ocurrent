module Job = Current.Job

module Metrics = struct
  open Prometheus

  let namespace = "ocurrent"
  let subsystem = "cache"

  let memory_cache_items =
    let help = "Number of results cached in RAM" in
    Gauge.v_label ~label_name:"id" ~help ~namespace ~subsystem "memory_cache_items"

  let evaluations_total =
    let help = "Number of evaluations performed" in
    Counter.v ~help ~namespace ~subsystem "evaluations_total"
end

(* For each live job, the (op, key) of the database entry it will create.
   This is used to show build history for live jobs, which aren't yet in the database. *)
let key_of_job_id = Hashtbl.create 10
let job_id_of_key = Hashtbl.create 10

module Schedule = struct
  type t = {
    valid_for : Duration.t option;
  }

  let v ?valid_for () = { valid_for }

  let default = v ()
end

let durations = Duration.[
  to_year, "years";
  to_day, "days";
  to_hour, "hours";
  to_min, "minutes";
  to_sec, "seconds"
]

let pp_duration_rough f d =
  let rec aux = function
    | [] -> Fmt.pf f "%.3f s" (Duration.to_f d)
    | (to_int, units) :: xs ->
      let i = to_int d in
      if i < 5 then aux xs
      else Fmt.pf f "%d %s" i units
  in
  aux durations

module Generic(Op : S.GENERIC) = struct
  module Value : sig
    (** Cache the value of the digest. *)

    type t

    val v : Op.Value.t -> t
    val value : t -> Op.Value.t
    val digest : t -> string
    val equal : t -> t -> bool
  end = struct
    type t = {
      value : Op.Value.t;
      digest : string;
    }

    let v value = { value; digest = Op.Value.digest value }
    let value t = t.value
    let digest t = t.digest
    let equal a b = a.digest = b.digest
  end

  module Instance = struct
    (** An Instance manages a single key. *)

    type op = {
      value : Value.t;                (* The value currently being set. *)
      job : Job.t;
      mutable autocancelled : bool;   (* This op is expected to fail *)
    }

    type latched = (Op.Outcome.t, [`Msg of string]) result option
    (** A previous outcome that can still be used while rebuilding. *)

    type t = {
      key : Op.Key.t;
      mutable build_number : int64;
      mutable ref_count : int;
      mutable last_set : Current.Engine.Step.t;
      mutable job_id : Current.job_id option;
      mutable current : string option;
      mutable desired : Value.t;
      mutable ctx : Op.t;
      mutable op : [
        | `Active of op * latched
        | `Finished of (Op.Outcome.t, [`Msg of string]) result
        | `Retry of latched
      ];
      mutable mtime : float;
      mutable expires : (float * (unit -> unit)) option;
      notify : unit Current_incr.var;
      release : unit -> unit;
    }

    let pp_op f (k, v) = Op.pp f (k, Value.value v)
    let pp_desired f t = pp_op f (t.key, t.desired)

    let pp f t =
      match t.op with
      | `Finished (Error (`Msg msg)) ->
        Fmt.pf f "%a: %s" pp_desired t msg
      | `Finished (Ok _) ->
        Fmt.pf f "%a (completed)" pp_desired t
      | `Retry _ ->
        Fmt.pf f "%a (retry scheduled)" pp_desired t
      | `Active (op, _) ->
        if Value.equal op.value t.desired then
          Fmt.pf f "%a (in-progress)" pp_op (t.key, op.value)
        else
          Fmt.pf f "%a (stale), then %a"
            pp_op (t.key, op.value)
            pp_desired t

    let invalidate t =
      match t.op with
      | `Retry _ ->
        t.current <- None;
        Db.invalidate ~op:Op.id (Op.Key.digest t.key)
      | _ -> assert false

    let notify t =
      Current_incr.change t.notify () ~eq:(fun _ _ -> false);
      Current.Engine.update ()

    let rec maybe_start ~config t =
      assert (t.ref_count > 0);
      match t.op with
      | `Finished (Error _) -> ()
      | `Active _ when not Op.auto_cancel -> ()
      | `Active (op, _) when Value.equal t.desired op.value -> ()
      | `Active (op, _) ->
        assert Op.auto_cancel;
        Log.info (fun f -> f "Auto-cancelling %a" pp_op (t.key, op.value));
        op.autocancelled <- true;
        Job.cancel op.job "Auto-cancelling job because it is no longer needed"
      | `Retry latched ->
        publish ~latched ~config t
      | `Finished outcome ->
        match t.current with
        | Some current when current = Value.digest t.desired -> ()
        | _ ->
          let latched = if Op.latched then Some outcome else None in
          publish ~latched ~config t
    and maybe_restart ~config t =
      maybe_start ~config t;
      notify t
    and publish ~latched ~config t =
      t.current <- None;
      let ctx = t.ctx in
      let switch = Current.Switch.create ~label:Op.id () in
      let priority = if latched = None then `High else `Low in
      let job = Job.create ~priority ~switch ~label:Op.id ~config () in
      let job_id = Job.id job in
      t.job_id <- Some job_id;
      let op = { value = t.desired; job; autocancelled = false } in
      let ready = !Job.timestamp () |> Unix.gmtime in
      t.op <- `Active (op, latched);
      let pp_op f = pp_op f (t.key, op.value) in
      Job.log job "New job: %t" pp_op;
      Current.Eio_env.fork_background (fun () ->
        ignore (Eio.Promise.await (Job.start_time job) : float);
        Eio.Fiber.yield ();
        notify t
      );
      let key_digest = Op.Key.digest t.key in
      Hashtbl.add key_of_job_id job_id (Op.id, key_digest);
      Hashtbl.add job_id_of_key (Op.id, key_digest) job_id;
      Current.Eio_env.fork_background (fun () ->
        Fun.protect
          (fun () ->
            let outcome =
              try Op.run ctx job t.key (Value.value op.value)
              with ex -> Error (`Msg (Printexc.to_string ex))
            in
            let end_time = Unix.gmtime @@ !Job.timestamp () in
            if op.autocancelled then (
              t.op <- `Retry latched;
              invalidate t
            ) else (
              let running =
                if Eio.Promise.is_resolved (Job.start_time job) then
                  Some (Unix.gmtime (Eio.Promise.await (Job.start_time job)))
                else if Stdlib.Result.is_ok outcome then
                  Fmt.failwith "Job.start not called!"
                else
                  None
              in
              let outcome =
                match Current.Job.cancelled_state op.job, outcome with
                | Error (`Msg msg), _ ->
                  Job.log job "%s" msg;
                  Error (`Msg "Cancelled")
                | Ok (), Ok _ -> Job.log job "Job succeeded"; outcome
                | Ok (), Error (`Msg m) ->
                  Job.log job "Job failed: %s" m;
                  match Current.Log_matcher.analyse_job job with
                  | None -> outcome
                  | Some e -> Error (`Msg e)
              in
              t.mtime <- !Job.timestamp ();
              let job_id = Job.id job in
              Db.record ~op:Op.id ~job_id
                ~key:key_digest
                ~value:(Value.digest op.value)
                ~ready ~running ~finished:end_time
                ~build:t.build_number
                (Stdlib.Result.map Op.Outcome.marshal outcome);
              t.build_number <- Int64.succ t.build_number;
              match outcome with
              | Ok outcome ->
                t.current <- Some (Value.digest op.value);
                t.op <- `Finished (Ok outcome);
              | Error e ->
                if Value.equal op.value t.desired then (
                  t.op <- `Finished (Error e)
                ) else (
                  t.op <- `Retry None;
                  invalidate t
                )
            )
          )
          ~finally:(fun () ->
            Hashtbl.remove key_of_job_id (Job.id job);
            Hashtbl.remove job_id_of_key (Op.id, key_digest);
            Current.Switch.turn_off switch;
            if t.ref_count > 0 then maybe_restart ~config t
            else t.release ()
          )
      )

    let limit_expires t time =
      let set () =
        let remaining_time = time -. !Job.timestamp () in
        let cancelled = ref false in
        Current.Eio_env.fork_background (fun () ->
          (try
            if remaining_time > 0.0 then !Job.sleep remaining_time;
            Eio.Fiber.yield ();
            if not !cancelled then (
              t.expires <- None;
              Log.info (fun f -> f "Result for %a has expired" pp_desired t);
              let latched =
                match t.op with
                | `Finished x -> Some x
                | `Retry x -> x
                | _ -> None
              in
              t.op <- `Retry latched;
              t.current <- None;
              match Current_incr.observe Current.Config.now with
              | Some config -> maybe_restart ~config t
              | None -> Log.warn (fun f -> f "Can't trigger restart as config is now None (shutting down?)")
            )
          with ex ->
            Log.err (fun f -> f "Expiry thread failed: %a" Fmt.exn ex))
        );
        let cancel () = cancelled := true in
        t.expires <- Some (time, cancel)
      in
      match t.expires with
      | Some (prev, _) when prev <= time -> ()
      | Some (_, cancel) -> cancel (); set ()
      | None -> set ()

    let cancel_expires t =
      match t.expires with
      | Some (_, cancel) -> cancel (); t.expires <- None
      | None -> ()

    let load ~release ctx key desired =
      let step_id = Current.Engine.Step.now () in
      let current, job_id, op, mtime, build_number =
        match Db.lookup ~op:Op.id (Op.Key.digest key) with
        | Some { Db.value; job_id; outcome; finished; build; rebuild; _ } ->
          let current, op = match outcome with
            | _ when rebuild -> None, `Retry None
            | Error e when value <> Value.digest desired ->
              let latched = if Op.latched then Some (Error e) else None in
              Some value, `Retry latched
            | outcome ->
              try Some value, `Finished (Result.map Op.Outcome.unmarshal outcome)
              with ex ->
                Log.warn (fun f -> f "Failed to restore %S cached outcome: %a (will rebuild)" Op.id Fmt.exn ex);
                Db.invalidate ~op:Op.id (Op.Key.digest key);
                None, `Retry None
          in
          current, Some job_id, op, finished, Int64.succ build
        | None -> None, None, `Retry None, Unix.gettimeofday (), 0L
      in
      let notify = Current_incr.var () in
      { key; current; desired; ctx; op; job_id; last_set = step_id;
        ref_count = 0; release; mtime; build_number; notify; expires = None }

    let register_resolved t ~schedule ~config =
      let key = t.key in
      match t.job_id with
      | None -> assert false
      | Some job_id ->
        let rebuild () =
          match t.op with
          | `Finished _ | `Retry _ ->
            t.op <- `Retry None;
            invalidate t;
            maybe_restart ~config t;
            Option.get t.job_id
          | `Active _ ->
            Log.info (fun f -> f "Rebuild(%a): already rebuilding" pp_op (key, t.desired));
            Option.get t.job_id
        in
        match schedule.Schedule.valid_for with
        | None ->
          Current.Job.register_actions job_id @@ object
            method pp f = pp f t
            method rebuild = Some rebuild
          end
        | Some duration ->
          let expires = Duration.to_f duration +. t.mtime in
          limit_expires t expires;
          Current.Job.register_actions job_id @@
          object
            method pp f =
              let remaining_time = expires -. !Job.timestamp () in
              if remaining_time <= 0.0 then
                Fmt.pf f "%a (expired)" pp_op (key, t.desired)
              else
                Fmt.pf f "%a will be invalid after %a"
                  pp_op (key, t.desired)
                  pp_duration_rough (Duration.of_f remaining_time)
            method rebuild = Some rebuild
          end

    let register_actions ~schedule ~config t =
      match t.op with
      | `Finished _ | `Retry _ -> register_resolved ~schedule ~config t
      | `Active _ ->
        cancel_expires t;
        Current.Job.register_actions (Option.get t.job_id) @@ object
          method pp f = pp f t
          method rebuild = None
        end

    let update ~value ~ctx t =
      let step_id = Current.Engine.Step.now () in
      let changed = not (Value.equal value t.desired) in
      if t.last_set = step_id then (
        if changed then
          Fmt.failwith "Error: instance %a set to different values in the same step!" pp_op (t.key, value);
      ) else (
        t.last_set <- step_id;
        t.ctx <- ctx;
        if changed then (
          t.desired <- value;
          match Op.latched, t.op with
          | _, (`Active _ | `Finished (Ok _)) -> ()
          | true, `Retry _ -> ()
          | true, `Finished (Error x) -> t.op <- `Retry (Some (Error x));
          | false, (`Finished (Error _) | `Retry _ )-> t.op <- `Retry None
        );
      )

    let run ~config ~schedule t =
      t.ref_count <- t.ref_count + 1;
      Current.Engine.on_disable (fun () ->
          t.ref_count <- t.ref_count - 1;
          if t.ref_count = 0 then (
            match t.op with
            | `Finished _ | `Retry _ ->
              cancel_expires t;
              t.release ()
            | `Active (op, _) ->
              if Op.auto_cancel then (
                op.autocancelled <- true;
                Job.cancel op.job "Auto-cancelling job because it is no longer needed"
              )
          )
        );
      maybe_start ~config t;
      Current_incr.read (Current_incr.of_var t.notify) @@ fun () ->
      Prometheus.Counter.inc_one Metrics.evaluations_total;
      register_actions ~config ~schedule t;
      let v, update =
        match t.op with
        | `Finished x -> (x :> Op.Outcome.t Current_term.Output.t), None
        | `Retry None -> Error (`Active `Ready), None
        | `Retry (Some latched) -> (latched :> Op.Outcome.t Current_term.Output.t), Some `Ready
        | `Active (op, latched) ->
          let a =
            let started = Job.start_time op.job in
            if not (Eio.Promise.is_resolved started) then
              if Job.is_waiting_for_confirmation op.job then
                `Waiting_for_confirmation
              else
                `Ready
            else
              `Running
          in
          match latched with
          | None -> Error (`Active a), None
          | Some latched -> (latched :> Op.Outcome.t Current_term.Output.t), Some a
      in
      let metadata = { Current.Metadata.job_id = t.job_id; update } in
      Current_incr.write (v, Some metadata)
  end

  module Instances = Map.Make(String)

  let instances : Instance.t Instances.t ref = ref Instances.empty

  let invalidate key =
    let key = Op.Key.digest key in
    match Instances.find_opt key !instances with
    | Some i ->
      i.op <- `Retry None;
      Instance.invalidate i
    | None ->
      Db.invalidate ~op:Op.id key

  let run ?(schedule=Schedule.default) ctx key value =
    Current_incr.of_cc begin
      Current_incr.read Current.Config.now @@ function
      | None -> Current_incr.write (Error (`Active `Ready), None)
      | Some config ->
        Log.debug (fun f -> f "set: %a" Op.pp (key, value));
        let key_digest = Op.Key.digest key in
        let value = Value.v value in
        let i =
          match Instances.find_opt key_digest !instances with
          | Some i ->
            Instance.update ~ctx i ~value;
            i
          | None ->
            let release () =
              assert (Instances.mem key_digest !instances);
              instances := Instances.remove key_digest !instances;
              Prometheus.Gauge.dec_one (Metrics.memory_cache_items Op.id)
            in
            let i = Instance.load ~release ctx key value in
            instances := Instances.add key_digest i !instances;
            Prometheus.Gauge.inc_one (Metrics.memory_cache_items Op.id);
            i
        in
        Instance.run ~config ~schedule i
    end

  let reset ~db =
    !instances |> Instances.iter (fun _ i -> i.Instance.ref_count <- -1);
    instances := Instances.empty;
    Prometheus.Gauge.set (Metrics.memory_cache_items Op.id) 0.0;
    if db then
      Db.drop_all Op.id
end

module Make(B : S.BUILDER) = struct
  module Adaptor = struct
    type t = B.t

    let id = B.id

    module Key = B.Key
    module Value = Current.Unit
    module Outcome = B.Value

    let run op job key () =
      B.build op job key

    let pp f (key, ()) = B.pp f key

    let auto_cancel = B.auto_cancel

    let latched = false
  end

  include Generic(Adaptor)

  let get ?schedule ctx key =
    run ?schedule ctx key ()
end

module Output(P : S.PUBLISHER) = struct
  module Adaptor = struct
    include P
    let run = P.publish
    let latched = false
  end

  include Generic(Adaptor)

  let set ?schedule ctx key value =
    run ?schedule ctx key value
end

module S = S

module Db = struct
  include Db

  let key ~job_id =
    lookup_job_id job_id |> Option.map snd

  let history ~limit ~job_id =
    let key =
      match Hashtbl.find_opt key_of_job_id job_id with
      | None -> Db.lookup_job_id job_id
      | Some _ as k -> k
    in
    match key with
    | None -> None, []
    | Some (op, key) ->
      let complete = Db.history ~limit ~op key in
      let active = Hashtbl.find_opt job_id_of_key (op, key) in
      active, complete
end

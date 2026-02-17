module Metrics = struct
  open Prometheus

  let namespace = "ocurrent"
  let subsystem = "pool"

  let qlen =
    let help = "Number of users waiting for a resource" in
    Gauge.v_label ~help ~label_name:"name" ~namespace ~subsystem "qlen"

  let wait_time =
    let help = "Time spent waiting for a resource" in
    Summary.v_label ~help ~label_name:"name" ~namespace ~subsystem
      "wait_time_seconds"

  let use_time =
    let help = "Time spent using a resource" in
    Summary.v_label ~help ~label_name:"name" ~namespace ~subsystem
      "use_time_seconds"

  let resources_in_use =
    let help = "Number of resources currently being used" in
    Gauge.v_label ~help ~label_name:"name" ~namespace ~subsystem
      "resources_in_use"

  let capacity =
    let help = "Total pool capacity" in
    Gauge.v_label ~help ~label_name:"name" ~namespace ~subsystem "capacity"
end

type priority = [ `High | `Low ]

(* Pool.get returns a (blocking_acquire, cancel) pair.
   blocking_acquire blocks the fiber until the resource is ready.
   cancel aborts the request if still pending.
   This split allows registering cancel hooks before blocking. *)
type 'a t = {
  name : string;
  get : priority:priority -> switch:Switch.t -> (unit -> 'a) * (unit -> unit);
}

module Local = struct
  type waiter = {
    resolver : [`Use | `Cancel] Eio.Promise.u;
    mutable cancelled : bool;
  }

  type t = {
    label : string;
    mutable used : int;
    capacity : int;
    queue_low : waiter Queue.t;
    queue_high : waiter Queue.t;
  }

  let rec take_next q =
    match Queue.peek_opt q with
    | None -> None
    | Some w ->
      ignore (Queue.pop q);
      if w.cancelled then take_next q
      else Some w

  let check t =
    if t.used < t.capacity then (
      let next =
        match take_next t.queue_high with
        | None -> take_next t.queue_low
        | Some _ as x -> x
      in
      next |> Option.iter @@ fun waiter ->
      t.used <- t.used + 1;
      Eio.Promise.resolve waiter.resolver `Use
    )

  let get t ~priority ~switch =
    let ready, resolver = Eio.Promise.create () in
    let queue =
      match priority with
      | `High -> t.queue_high
      | `Low -> t.queue_low
    in
    let waiter = { resolver; cancelled = false } in
    Queue.push waiter queue;
    let cancel () =
      waiter.cancelled <- true;
      if not (Eio.Promise.is_resolved ready) then
        Eio.Promise.resolve resolver `Cancel
    in
    check t;
    let start_wait = Unix.gettimeofday () in
    Prometheus.Gauge.inc_one (Metrics.qlen t.label);
    Switch.add_hook_or_exec switch cancel;
    (* Return a blocking acquire function and a cancel function *)
    let acquire () =
      let result = Eio.Promise.await ready in
      Prometheus.Gauge.dec_one (Metrics.qlen t.label);
      match result with
      | `Cancel -> Fmt.failwith "Cancelled waiting for resource from pool %S" t.label
      | `Use ->
        let stop_wait = Unix.gettimeofday () in
        Prometheus.Summary.observe (Metrics.wait_time t.label) (stop_wait -. start_wait);
        Prometheus.Gauge.inc_one (Metrics.resources_in_use t.label);
        Switch.add_hook_or_fail switch (fun () ->
            assert (t.used > 0);
            Prometheus.Gauge.dec_one (Metrics.resources_in_use t.label);
            t.used <- t.used - 1;
            let release_time = Unix.gettimeofday () in
            Prometheus.Summary.observe (Metrics.use_time t.label) (release_time -. stop_wait);
            check t
          )
    in
    acquire, cancel

  let create ~label capacity =
    Prometheus.Gauge.set (Metrics.capacity label) (float_of_int capacity);
    let t = { label; used = 0; capacity;
      queue_low = Queue.create ();
      queue_high = Queue.create ()
    } in
    { name = label; get = get t }
end

let create = Local.create

let of_fn ~label get = { name = label; get }

let get t = t.get

let pp f t =
  Fmt.string f t.name

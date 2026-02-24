(* Shared EIO environment state.
   Used to break dependency cycles between Config and Job.
   Set by Engine.create before use. *)

(* For unit-tests: *)
let timestamp = ref Unix.gettimeofday
let sleep : (float -> unit) ref = ref (fun _ -> failwith "sleep: EIO environment not initialized")

(* Network capability for HTTP clients in plugins *)
let eio_net : Eio_unix.Net.t option ref = ref None

let net () =
  match !eio_net with
  | Some net -> net
  | None -> failwith "net: EIO environment not initialized"

(* Fork a background fiber. Queues the function if EIO is not yet running. *)
let pending_forks : (unit -> unit) Queue.t = Queue.create ()
let eio_sw : Eio.Switch.t option ref = ref None

let fork_background fn =
  match !eio_sw with
  | Some sw ->
    Eio.Fiber.fork ~sw (fun () ->
      try fn ()
      with exn -> Log.err (fun f -> f "Background fiber failed: %a" Fmt.exn exn)
    )
  | None ->
    Queue.push fn pending_forks

let drain_pending_forks () =
  match !eio_sw with
  | None -> ()
  | Some sw ->
    while not (Queue.is_empty pending_forks) do
      let fn = Queue.pop pending_forks in
      Eio.Fiber.fork ~sw (fun () ->
        try fn ()
        with exn -> Log.err (fun f -> f "Background fiber failed: %a" Fmt.exn exn)
      )
    done

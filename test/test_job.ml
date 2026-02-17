module Job = Current.Job

let read path =
  let ch = open_in_bin (Fpath.to_string path) in
  let data = really_input_string ch (in_channel_length ch) in
  close_in ch;
  data

let ( >>!= ) x f =
  match x with
  | Ok y -> f y
  | Error `Msg m -> failwith m

let streams () =
  Job.timestamp := (fun () -> 0.0);
  let switch = Current.Switch.create ~label:"streams" () in
  let config = Current.Config.v () in
  let job = Job.create ~switch ~label:"streams" ~config () in
  let log_data = Job.wait_for_log_data job in
  assert (not (Eio.Promise.is_resolved log_data));
  let cmd = ("", [| "sh"; "-c"; "echo out1; echo >&2 out2; echo out3" |]) in
  Current.Process.exec ~cancellable:true ~job cmd >>!= fun () ->
  Current.Switch.turn_off switch;
  assert (Eio.Promise.is_resolved log_data);
  let path = Job.log_path (Job.id job) |> Stdlib.Result.get_ok in
  Alcotest.(check string) "Combined results" "1970-01-01 00:00.00: Exec: \"sh\" \"-c\" \"echo out1; echo >&2 out2; echo out3\"\n\
                                              out1\nout2\nout3\n" (read path)

let output () =
  Job.timestamp := (fun () -> 0.0);
  let switch = Current.Switch.create ~label:"output" () in
  let config = Current.Config.v () in
  let job = Job.create ~switch ~label:"output" ~config () in
  let cmd = ("", [| "sh"; "-c"; "echo out1; echo >&2 out2; echo out3" |]) in
  Current.Process.check_output ~cancellable:true ~job cmd >>!= fun out ->
  Current.Switch.turn_off switch;
  Alcotest.(check string) "Output" "out1\nout3\n" out;
  let path = Job.log_path (Job.id job) |> Stdlib.Result.get_ok in
  Alcotest.(check string) "Log" "1970-01-01 00:00.00: Exec: \"sh\" \"-c\" \"echo out1; echo >&2 out2; echo out3\"\n\
                                 out2\n" (read path)

let pp_cmd ppf (v, args) =
  let remove_token s =
    match Astring.String.cut ~sep:":" s with
    | Some ("token", _secret) -> "token:<TOKEN>"
    | _ -> s
  in
  Current.Process.pp_cmd ppf (v, Array.map remove_token args)

let pp_command () =
  Job.timestamp := (fun () -> 0.0);
  let switch = Current.Switch.create ~label:"command" () in
  let config = Current.Config.v () in
  let job = Job.create ~switch ~label:"output" ~config () in
  let cmd = ("", [| "echo"; "token:abcdefgh" |]) in
  Current.Process.check_output ~pp_cmd ~cancellable:true ~job cmd >>!= fun out ->
  Current.Switch.turn_off switch;
  Alcotest.(check string) "Output" "token:abcdefgh\n" out;
  let path = Job.log_path (Job.id job) |> Stdlib.Result.get_ok in
  Alcotest.(check string) "Log" "1970-01-01 00:00.00: Exec: \"echo\" \"token:<TOKEN>\"\n" (read path)

let cancel () =
  Job.timestamp := (fun () -> 0.0);
  let sw = Option.get !Current.Eio_env.eio_sw in
  let switch = Current.Switch.create ~label:"cancel" () in
  let config = Current.Config.v () in
  let job = Job.create ~switch ~label:"output" ~config () in
  let cmd = ("", [| "sleep"; "120" |]) in
  let result_promise, set_result = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
    let res = Current.Process.exec ~cancellable:true ~job cmd in
    Eio.Promise.resolve set_result res
  );
  Eio.Fiber.yield ();
  Current.Job.cancel job "Timeout";
  let res = Eio.Promise.await result_promise in
  begin match res with
    | Ok () -> Alcotest.fail "Should have failed!"
    | Error `Msg m when Astring.String.is_prefix ~affix:"Command \"sleep\" \"120\" failed with signal" m -> ()
    | Error `Msg m -> Alcotest.failf "Expected signal error, not %S" m
  end;
  let path = Job.log_path (Job.id job) |> Stdlib.Result.get_ok in
  Alcotest.(check string) "Log" "1970-01-01 00:00.00: Exec: \"sleep\" \"120\"\n\
                                 1970-01-01 00:00.00: Cancelling: Timeout\n" (read path)

let pool () =
  let sw = Option.get !Current.Eio_env.eio_sw in
  let config = Current.Config.v () in
  let pool = Current.Pool.create ~label:"test" 1 in
  let sw1 = Current.Switch.create ~label:"cancel-1" () in
  let sw2 = Current.Switch.create ~label:"cancel-2" () in
  let job1 = Job.create ~switch:sw1 ~label:"job-1" ~config () in
  let job2 = Job.create ~switch:sw2 ~label:"job-2" ~config () in
  let s1, r1 = Eio.Promise.create () in
  let s2, r2 = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
    Job.start ~pool ~level:Current.Level.Harmless job1;
    Eio.Promise.resolve r1 ()
  );
  Eio.Fiber.fork ~sw (fun () ->
    Job.start ~pool ~level:Current.Level.Harmless job2;
    Eio.Promise.resolve r2 ()
  );
  Eio.Fiber.yield ();
  Alcotest.(check bool) "First job started" true (Eio.Promise.is_resolved s1);
  Alcotest.(check bool) "Second job queued" false (Eio.Promise.is_resolved s2);
  Current.Switch.turn_off sw1;
  Eio.Fiber.yield ();
  Alcotest.(check bool) "Second job ready" true (Eio.Promise.is_resolved s2);
  Current.Switch.turn_off sw2

let pool_cancel () =
  let sw = Option.get !Current.Eio_env.eio_sw in
  let config = Current.Config.v () in
  let pool = Current.Pool.create ~label:"test" 0 in
  let sw1 = Current.Switch.create ~label:"cancel-1" () in
  let job1 = Job.create ~switch:sw1 ~label:"job-1" ~config () in
  let s1, r1 = Eio.Promise.create () in
  let s1_result : (unit, exn) result ref = ref (Ok ()) in
  Eio.Fiber.fork ~sw (fun () ->
    (try
       Job.start ~pool ~level:Current.Level.Harmless job1
     with exn ->
       s1_result := Error exn);
    Eio.Promise.resolve r1 ()
  );
  Eio.Fiber.yield ();
  Alcotest.(check bool) "Job queued" false (Eio.Promise.is_resolved s1);
  Current.Job.cancel job1 "Cancel";
  Eio.Fiber.yield ();
  Job.log job1 "Continuing job for a bit";
  Alcotest.(check bool) "Job cancelled" true (Eio.Promise.is_resolved s1);
  (match !s1_result with
   | Error (Failure msg) ->
     Alcotest.(check string) "Cancel message"
       "Cancelled waiting for resource from pool \"test\"" msg
   | Error exn -> Alcotest.failf "Unexpected exception: %s" (Printexc.to_string exn)
   | Ok () -> Alcotest.fail "Expected cancellation exception")

let pool_priority () =
  let sw = Option.get !Current.Eio_env.eio_sw in
  let config = Current.Config.v () in
  let pool = Current.Pool.create ~label:"test" 1 in
  let sw1 = Current.Switch.create ~label:"cancel-1" () in
  let sw2 = Current.Switch.create ~label:"cancel-2" () in
  let sw3 = Current.Switch.create ~label:"cancel-3" () in
  let job1 = Job.create ~switch:sw1 ~label:"job-1" ~config () in
  let job2 = Job.create ~switch:sw2 ~label:"job-2" ~config () in
  let job3 = Job.create ~priority:`High ~switch:sw3 ~label:"job-3" ~config () in
  let s1, r1 = Eio.Promise.create () in
  let s2, r2 = Eio.Promise.create () in
  let s3, r3 = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
    Job.start ~pool ~level:Current.Level.Harmless job1;
    Eio.Promise.resolve r1 ()
  );
  Eio.Fiber.fork ~sw (fun () ->
    Job.start ~pool ~level:Current.Level.Harmless job2;
    Eio.Promise.resolve r2 ()
  );
  Eio.Fiber.fork ~sw (fun () ->
    Job.start ~pool ~level:Current.Level.Harmless job3;
    Eio.Promise.resolve r3 ()
  );
  Eio.Fiber.yield ();
  Alcotest.(check bool) "First job started" true (Eio.Promise.is_resolved s1);
  Alcotest.(check bool) "Second job queued" false (Eio.Promise.is_resolved s2);
  Alcotest.(check bool) "Third job queued" false (Eio.Promise.is_resolved s3);
  Current.Switch.turn_off sw1;
  Eio.Fiber.yield ();
  Alcotest.(check bool) "Second job queued" false (Eio.Promise.is_resolved s2);
  Alcotest.(check bool) "High-priority third job ready" true (Eio.Promise.is_resolved s3);
  Current.Switch.turn_off sw3;
  Eio.Fiber.yield ();
  Alcotest.(check bool) "Second job ready" true (Eio.Promise.is_resolved s2);
  Current.Switch.turn_off sw2

let tests =
  [
    Driver.test_case_gc "streams" streams;
    Driver.test_case_gc "output" output;
    Driver.test_case_gc "pp_cmd" pp_command;
    Driver.test_case_gc "cancel" cancel;
    Driver.test_case_gc "pool" pool;
    Driver.test_case_gc "pool_cancel" pool_cancel;
    Driver.test_case_gc "pool_priority" pool_priority;
  ]

open Core
open Async
open Vcaml
open Vcaml_test_helpers

(* Neovim accepts connections and buffers our requests even when it is not in a state
   where it can service them (e.g., it is suspended or is sitting at a prompt). These
   tests demonstrate that VCaml gives up instead of waiting forever, and that it releases
   the connection when it does. *)

(* These tests take control of timing in three steps:

   1. Synchronize on the alarm under test existing. Alarms only exist once the jobs that
      schedule them have run, and some of those jobs depend on real IO the scheduler
      cannot see (e.g. [attach] must get through [Tcp.connect] before it schedules its
      handshake timeout), so tests wait for an explicitly ordered event past that point
      before touching the clock.
   2. Advance the synthetic clock by exactly the bound under test. [advance_by_alarms_by]
      stops at every intervening alarm, and [wait_for] lets the jobs downstream of each
      alarm settle before the clock moves again.
   3. [await_with_backstop] the operation rather than polling it. Once its alarms have
      fired, the operation completes without further clock advancement, but its final
      steps cross into helper threads (closing fds, flushing writers) whose completions
      are invisible to [yield_until_no_jobs_remain], so the only race-free move is to
      genuinely wait. The backstop is real time and generous: it only matters when a
      regression has reintroduced an unbounded wait, in which case the test fails fast
      with this message instead of hanging until the test timeout. *)
let advance_clock time_source ~by =
  Time_source.advance_by_alarms_by
    time_source
    by
    ~wait_for:Scheduler.yield_until_no_jobs_remain
;;

let await_with_backstop deferred =
  match%bind with_timeout (Time_float.Span.of_int_sec 60) deferred with
  | `Result value -> return value
  | `Timeout ->
    failwith "Operation did not complete within 60s (real time) of its alarms firing"
;;

let%expect_test "Attaching to an unresponsive peer fails and releases the connection" =
  Expect_test_helpers_async.within_temp_dir (fun () ->
    let%bind initially_registered = Private.num_shutdown_callbacks_for_tests () in
    let print_currently_registered () =
      let%map registered = Private.num_shutdown_callbacks_for_tests () in
      let currently_registered = registered - initially_registered in
      print_s [%message (currently_registered : int)]
    in
    let socket = "socket" in
    let%bind server =
      Tcp.Server.create_sock
        ~on_handler_error:`Raise
        (Tcp.Where_to_listen.of_file socket)
        (fun (_ : Socket.Address.Unix.t) (_ : ([ `Active ], _) Socket.t) ->
           Deferred.never ())
    in
    let time_source = Time_source.create ~now:Time_ns.epoch () in
    let transport_established = Ivar.create () in
    let client =
      let client =
        Client.create
          ~name:"test-client"
          ~on_error:(`Call (fun error -> print_s [%sexp (error : Vcaml_error.t)]))
      in
      Private.attach_client
        ~wrap_connection:(fun reader writer ->
          Ivar.fill_exn transport_established ();
          return (reader, writer))
        client
        ~time_source:(Time_source.read_only time_source)
        (Socket (`Address socket))
    in
    (* Once [transport_established] is filled, the outcome of [attach_client] is waiting
       only for the [Time_source.with_timeout] wrapping the handshake. The yield lets it
       actually schedule that timeout before we advance the clock. *)
    let%bind () = Ivar.read transport_established in
    let%bind () = Scheduler.yield_until_no_jobs_remain () in
    let%bind () = advance_clock time_source ~by:(Time_ns.Span.of_int_sec 10) in
    let%bind client = await_with_backstop client in
    print_s [%sexp (Or_error.ignore_m client : unit Or_error.t)];
    [%expect
      {|
      (Error
       ("Failed to initialize VCaml client test-client"
        ("Setup handshake timed out." (timeout 10s))))
      |}];
    let%bind () = print_currently_registered () in
    [%expect {| (currently_registered 0) |}];
    Tcp.Server.close server ~close_existing_connections:true)
;;

let attach_to_neovim time_source =
  let%bind working_dir = Sys.getcwd () in
  let%map client, nvim =
    let client = Client.create ~name:"test-client" ~on_error:`Raise in
    Private.attach_client
      client
      (Embed
         { prog = Private.neovim_path
         ; args = [ "--headless"; "-n"; "--embed"; "--clean" ]
         ; working_dir
         ; env = `Extend [ "NVIM_RPLUGIN_MANIFEST", "rplugin.vim" ]
         })
      ~time_source:(Time_source.read_only time_source)
    >>| ok_exn
  in
  client, nvim
;;

let%expect_test "[close] completes when Neovim is unresponsive" =
  Expect_test_helpers_async.within_temp_dir (fun () ->
    let time_source = Time_source.create ~now:Time_ns.epoch () in
    let%bind client, nvim = attach_to_neovim time_source in
    (* Suspending Neovim leaves it unable to process the request [close] sends it. *)
    Process.send_signal nvim Signal.stop;
    let closed = Client.close client in
    let%bind () = advance_clock time_source ~by:(Time_ns.Span.of_int_sec 10) in
    let%bind () = await_with_backstop closed in
    print_endline "Closed";
    [%expect {| Closed |}];
    Process.send_signal nvim Signal.cont;
    let%bind exit_or_signal = Process.wait nvim in
    print_s [%message "nvim exited" (exit_or_signal : Unix.Exit_or_signal.t)];
    [%expect {| ("nvim exited" (exit_or_signal (Error (Exit_non_zero 1)))) |}];
    return ())
;;

let%expect_test "[close] completes when Neovim becomes unresponsive during a heartbeat" =
  Expect_test_helpers_async.within_temp_dir (fun () ->
    Dynamic.set_root Backtrace.elide true;
    let time_source = Time_source.create ~now:Time_ns.epoch () in
    let%bind client, nvim = attach_to_neovim time_source in
    let function_name = "rpc_that_stops_neovim" in
    (* Filled with [Client.close]'s result so the test can wait for the close to complete. *)
    let closed = Ivar.create () in
    let () =
      (* VCaml heartbeats Neovim while Neovim is blocked on an [rpcrequest], so this is
         the one context in which [close] has to wait for a heartbeat to come back. *)
      Ocaml_from_nvim.register_request_blocking
        (Connected client)
        ~name:function_name
        ~type_:Ocaml_from_nvim.Blocking.(return Nil)
        ~f:(fun ~run_in_background:_ ~client ->
          Process.send_signal nvim Signal.stop;
          (* Advancing the clock sends a heartbeat that Neovim will never answer. *)
          let%bind () = advance_clock time_source ~by:(Time_ns.Span.of_int_sec 1) in
          Ivar.fill_exn closed (Client.close client);
          let%bind () = advance_clock time_source ~by:(Time_ns.Span.of_int_sec 10) in
          let%bind () = await_with_backstop (Ivar.read closed |> Deferred.join) in
          Deferred.Or_error.return ())
    in
    let channel = Client.channel client in
    let%bind result =
      Nvim.call_function
        client
        ~name:(`Viml "rpcrequest")
        ~type_:Nvim.Func.(Int @-> String @-> return Nil)
        channel
        function_name
      |> with_timeout (Time_float.Span.of_int_sec 15)
    in
    print_s [%sexp (result : [ `Result of unit Or_error.t | `Timeout ])];
    [%expect
      {|
      (Result
       (Error
        (("Consumer left without responding"
          (request
           (Array
            ((Int 0) (Int 2) (String nvim_call_function)
             (Array
              ((String rpcrequest)
               (Array ((Int 1) (String rpc_that_stops_neovim)))))))))
         (("Called from"
           lib/vcaml/test/semantics/test_unresponsive_nvim.ml:LINE:COL)))))
      |}];
    let%bind () = Ivar.read closed |> Deferred.join in
    Process.send_signal nvim Signal.cont;
    let%bind exit_or_signal = Process.wait nvim in
    print_s [%message "nvim exited" (exit_or_signal : Unix.Exit_or_signal.t)];
    [%expect {| ("nvim exited" (exit_or_signal (Error (Exit_non_zero 1)))) |}];
    Dynamic.set_root Backtrace.elide false;
    return ())
;;

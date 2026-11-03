open Core
open Async
open Vcaml
open Vcaml_test_helpers

let%expect_test "Events are typed correctly" =
  with_client (fun client ->
    let typed_events = Autocmd.Event.all in
    let%bind documented_events, missing_events =
      let%bind runtime =
        Nvim.eval_viml_expression client "$VIMRUNTIME" ~result_type:String >>| ok_exn
      in
      let%map tags = Reader.file_lines (runtime ^/ "doc/tags") in
      List.filter_map tags ~f:(fun line ->
        match String.split line ~on:'\t' with
        | [ ("Cmd-event" | "FileExplorer" | "UserGettingBored"); _; _ ] -> None
        | [ tag; "autocmd.txt"; _pattern ] ->
          (match Char.is_uppercase tag.[0] with
           | false -> None
           | true ->
             (match tag.[0] with
              | ('E' | 'W')
                when String.drop_prefix tag 1 |> Int.of_string_opt |> Option.is_some ->
                (* Omit tags for warnings and errors. *)
                None
              | _ -> Some tag))
        | [ tag; "lsp.txt"; _pattern ] ->
          (match Char.is_uppercase tag.[0] with
           | false -> None
           | true ->
             (match tag with
              | "LSP" -> None
              | _ when String.is_prefix tag ~prefix:"Client:" ->
                (* The [Client:] entries refer to methods from the [lsp.client] module,
                   not Neovim events. *)
                None
              | _ -> Some tag))
        | _ -> None)
      |> List.partition_map ~f:(fun event ->
        match Autocmd.Event.of_string event with
        | event -> First event
        | exception _ -> Second event)
    in
    let extra_events =
      Set.diff
        (Autocmd.Event.Set.of_list typed_events)
        (Autocmd.Event.Set.of_list documented_events)
    in
    print_s
      [%message.omit_nil
        (missing_events : string list) (extra_events : Autocmd.Event.Set.t)];
    [%expect {| () |}];
    Deferred.Or_error.return ())
;;

module Maybe_group = Comparable.Make_plain (struct
    type t = Autocmd.Group.t option [@@deriving compare, sexp_of]
  end)

let%expect_test "get, create, delete, clear" =
  with_client (fun client ->
    let open Deferred.Or_error.Let_syntax in
    let all_events = Nonempty_list.of_list_exn Autocmd.Event.all in
    let print_summary () =
      let%map autocmds =
        Autocmd.get client ()
        >>| Maybe_group.Map.of_list_with_key_multi ~get_key:(fun { Autocmd.group; _ } ->
          group)
        >>| Map.map ~f:(fun autocmds -> List.length autocmds)
      in
      autocmds
      |> Map.to_alist
      |> List.map ~f:(fun (group, count) ->
        [%message (group : Autocmd.Group.t option) (count : int)])
      |> [%sexp_of: Sexp.t list]
      |> print_s
    in
    let%bind () = print_summary () in
    (* This is a summary of the initial autocommands from the runtime. The output is
       stable modulo version upgrades, and changes due to upgrades are innocuous. *)
    [%expect
      {|
      (((group ()) (count 9)) ((group (1)) (count 1)) ((group (2)) (count 5))
       ((group (3)) (count 1)) ((group (4)) (count 1)) ((group (5)) (count 1))
       ((group (6)) (count 1)) ((group (7)) (count 6)) ((group (8)) (count 1))
       ((group (9)) (count 88)) ((group (10)) (count 10)) ((group (11)) (count 3))
       ((group (12)) (count 48)) ((group (13)) (count 12))
       ((group (14)) (count 23)) ((group (15)) (count 63)) ((group (16)) (count 3))
       ((group (17)) (count 1)) ((group (18)) (count 2)) ((group (19)) (count 1)))
      |}];
    let%bind () =
      Autocmd.get client ()
      >>| List.map ~f:(fun event -> event.Autocmd.group)
      >>| List.filter_opt
      >>| List.dedup_and_sort ~compare:Autocmd.Group.compare
      >>= Deferred.Or_error.List.iter ~how:`Sequential ~f:(fun group ->
        Autocmd.clear client () ~group:(`Group group) ~events:all_events)
    in
    let%bind () = print_summary () in
    [%expect {| (((group ()) (count 9))) |}];
    let%bind () = Autocmd.clear client () ~group:`Not_in_any_group ~events:all_events in
    let%bind () = print_summary () in
    [%expect {| () |}];
    let get_and_print ?group ?events ?patterns_or_buffer () =
      Autocmd.get client ?group ?events ?patterns_or_buffer ()
      >>| List.iter ~f:(fun autocmd -> print_s [%sexp (autocmd : Autocmd.t)])
    in
    let%bind group1 = Autocmd.Group.create client "MyGroup1" in
    let%bind group2 = Autocmd.Group.create client "MyGroup2" in
    let%bind autocmd1 =
      Autocmd.create
        client
        ~description:"First autocmd"
        ~once:true
        ~nested:true
        ~group:group1
        ~patterns_or_buffer:(Buffer Current)
        ~events:[ WinEnter ]
        (Viml "echo 'Hello!'")
    in
    let%bind (_ : Autocmd.Id.t) =
      Autocmd.create
        client
        ~description:"Second autocmd"
        ~group:group2
        ~patterns_or_buffer:(Patterns [ "*.lua" ])
        ~events:[ FileType ]
        (Viml "echo 'Hello, Lua!'")
    in
    let%bind (_ : Autocmd.Id.t) =
      Autocmd.create
        client
        ~description:"Third autocmd"
        ~group:group2
        ~patterns_or_buffer:(Patterns [ "*" ])
        ~events:[ BufWinEnter ]
        (Viml "echo 'BufWinEnter'")
    in
    let%bind () = get_and_print ~events:[ WinLeave ] () in
    [%expect {| |}];
    let%bind () = get_and_print ~events:[ WinEnter ] () in
    [%expect
      {|
      ((id (17)) (group (20)) (group_name (MyGroup1))
       (description ("First autocmd")) (event WinEnter)
       (pattern_or_buffer (Buffer 1)) (once true) (command "echo 'Hello!'"))
      |}];
    let%bind () = get_and_print ~group:group1 () in
    [%expect
      {|
      ((id (17)) (group (20)) (group_name (MyGroup1))
       (description ("First autocmd")) (event WinEnter)
       (pattern_or_buffer (Buffer 1)) (once true) (command "echo 'Hello!'"))
      |}];
    let%bind () = get_and_print ~group:group2 () in
    [%expect
      {|
      ((id (19)) (group (21)) (group_name (MyGroup2))
       (description ("Third autocmd")) (event BufWinEnter)
       (pattern_or_buffer (Pattern *)) (once false) (command "echo 'BufWinEnter'"))
      ((id (18)) (group (21)) (group_name (MyGroup2))
       (description ("Second autocmd")) (event FileType)
       (pattern_or_buffer (Pattern *.lua)) (once false)
       (command "echo 'Hello, Lua!'"))
      |}];
    let%bind () = get_and_print ~patterns_or_buffer:(Patterns [ "*.lua" ]) () in
    [%expect
      {|
      ((id (18)) (group (21)) (group_name (MyGroup2))
       (description ("Second autocmd")) (event FileType)
       (pattern_or_buffer (Pattern *.lua)) (once false)
       (command "echo 'Hello, Lua!'"))
      |}];
    let%bind () = get_and_print ~patterns_or_buffer:(Buffer Current) () in
    [%expect
      {|
      ((id (17)) (group (20)) (group_name (MyGroup1))
       (description ("First autocmd")) (event WinEnter)
       (pattern_or_buffer (Buffer 1)) (once true) (command "echo 'Hello!'"))
      |}];
    let%bind () =
      Autocmd.clear
        client
        ~patterns_or_buffer:(Patterns [ "*" ])
        ()
        ~group:(`Group group2)
        ~events:[ BufWinEnter; BufWinLeave ]
    in
    let%bind () = get_and_print () in
    [%expect
      {|
      ((id (18)) (group (21)) (group_name (MyGroup2))
       (description ("Second autocmd")) (event FileType)
       (pattern_or_buffer (Pattern *.lua)) (once false)
       (command "echo 'Hello, Lua!'"))
      ((id (17)) (group (20)) (group_name (MyGroup1))
       (description ("First autocmd")) (event WinEnter)
       (pattern_or_buffer (Buffer 1)) (once true) (command "echo 'Hello!'"))
      |}];
    let%bind () = Autocmd.Group.delete client group2 in
    let%bind () = get_and_print () in
    [%expect
      {|
      ((id (17)) (group (20)) (group_name (MyGroup1))
       (description ("First autocmd")) (event WinEnter)
       (pattern_or_buffer (Buffer 1)) (once true) (command "echo 'Hello!'"))
      |}];
    let%bind () = Autocmd.delete client autocmd1 in
    let%bind () = get_and_print () in
    [%expect {| |}];
    return ())
;;

let%expect_test "exec" =
  with_ui_client ~args:[ "--noplugin"; "--cmd"; "set shortmess+=I" ] (fun client ui ->
    let open Deferred.Or_error.Let_syntax in
    let%bind group = Autocmd.Group.create client "Test group" in
    let%bind (_ : Autocmd.Id.t) =
      Autocmd.create
        client
        ~description:"Say hello"
        ~group
        ~events:[ User ]
        ~patterns_or_buffer:(Buffer Current)
        (Viml {| echo "Hello!" |})
    in
    let%bind () =
      Autocmd.exec client () ~events:[ User ] ~patterns_or_buffer:(Buffer Current)
    in
    let%bind () = get_screen_contents ui >>| print_endline in
    [%expect
      {|
      ╭────────────────────────────────────────────────────────────────────────────────╮
      │                                                                                │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │~                                                                               │
      │[No Name]                                                     0,0-1          All│
      │Hello!                                                                          │
      ╰────────────────────────────────────────────────────────────────────────────────╯
      |}];
    return ())
;;

let print_num_internal_augroups client =
  let%map.Deferred.Or_error augroups =
    Nvim.call_function
      client
      ~name:(`Viml "getcompletion")
      ~type_:Nvim.Func.(String @-> String @-> return (Array String))
      "vcaml_internal__"
      "augroup"
  in
  let num_internal_augroups = List.length augroups in
  print_s [%message (num_internal_augroups : int)]
;;

(* Buffer-local RPC callbacks need an autocmd to unregister the RPC when the buffer goes
   away, and that autocmd goes in VCaml's internal augroup. *)
let set_buffer_local_rpc_keymap client =
  Keymap.set
    client
    ~mode:Normal
    ~scope:(`Buffer_local Current)
    ~lhs:"a"
    ~rhs:
      (Ocaml_from_nvim.Callback.anon_rpc (fun ~run_in_background:_ ~client:_ ->
         Deferred.Or_error.return ()))
    ()
;;

let%expect_test "VCaml's internal augroup is only created when it's needed" =
  with_client (fun client ->
    let open Deferred.Or_error.Let_syntax in
    let%bind () = print_num_internal_augroups client in
    [%expect {| (num_internal_augroups 0) |}];
    let%bind () = set_buffer_local_rpc_keymap client in
    let%bind () = print_num_internal_augroups client in
    [%expect {| (num_internal_augroups 1) |}];
    return ())
;;

(* This guards against a deadlock that AIDE nearly introduced by closing over [client] in
   [connect] and using it later to lazily create the internal augroup. *)
let%expect_test "The internal augroup can be created from inside a blocking callback" =
  (* We run on the wall clock rather than the default (non-advancing) test time source so
     that if the group were created with the client that runs in the background - which
     would hang, since this test's callback holds permission to run - the timeout below
     and the one in [close] both fire and the test fails instead of hanging. *)
  with_client ~time_source:(Time_source.wall_clock ()) (fun client ->
    let open Deferred.Or_error.Let_syntax in
    let function_name = "rpc" in
    let () =
      Ocaml_from_nvim.register_request_blocking
        (Connected client)
        ~name:function_name
        ~type_:Ocaml_from_nvim.Blocking.(return Nil)
        ~f:(fun ~run_in_background:_ ~client ->
          (* The group has to be created with the client that needs it. Creating it with
             the client that runs in the background instead would wait for permission to
             run, which this callback holds until it returns. *)
          set_buffer_local_rpc_keymap client)
    in
    let channel = Client.channel client in
    let%bind result =
      Nvim.call_function
        client
        ~name:(`Viml "rpcrequest")
        ~type_:Nvim.Func.(Int @-> String @-> return Nil)
        channel
        function_name
      |> with_timeout (Time_float.Span.of_int_sec 10)
      |> Deferred.ok
    in
    print_s [%sexp (result : [ `Result of unit Or_error.t | `Timeout ])];
    [%expect {| (Result (Ok ())) |}];
    let%bind () =
      match result with
      (* Neovim is still blocked on the callback, so this query would not come back. *)
      | `Timeout -> return ()
      | `Result (_ : unit Or_error.t) -> print_num_internal_augroups client
    in
    [%expect {| (num_internal_augroups 1) |}];
    return ())
;;

let%expect_test "[close] removes the internal augroup from Neovim" =
  (* Neovim is embedded here, so it exits when the [with_client] client closes. We create
     the group with a second client (attached over the socket Neovim listens on in
     [with_client]'s temp dir) and use the embedding client to observe Neovim after that
     second client has closed. *)
  with_client (fun observer ->
    let open Deferred.Or_error.Let_syntax in
    let%bind client = socket_client "socket" in
    let%bind () = set_buffer_local_rpc_keymap client in
    let%bind () = print_num_internal_augroups observer in
    [%expect {| (num_internal_augroups 1) |}];
    (* [close] sends the deletion before the request it waits for, and this Neovim is
       healthy and services requests in order, so it has run the deletion before it
       answers the query below. *)
    let%bind () = Client.close client |> Deferred.ok in
    let%bind () = print_num_internal_augroups observer in
    [%expect {| (num_internal_augroups 0) |}];
    return ())
;;

(* Records the messages we send Neovim so we can see exactly which requests [close] makes.
   [close] should only try to delete the internal augroup if it was created. *)
let print_requests_sent_during_close ~create_internal_augroup =
  Expect_test_helpers_async.within_temp_dir (fun () ->
    let requests_sent = Queue.create () in
    let wrap_connection reader writer =
      let%map reader, writer, `Stopped_reading _, `Stopped_writing _ =
        Msgpack_debug.Man_in_the_middle_debugger.wrap_connection_to_peer
          { name = "Neovim"; reader; writer }
          ~my_name:"Plugin"
          ~f:(function
          | `Received -> ignore
          | `Sent ->
            (function
              | Msgpack.Array (Int 0 :: Int _ :: String method_name :: _)
              | Msgpack.Array (Int 2 :: String method_name :: _) ->
                Queue.enqueue requests_sent method_name
              | _ -> Queue.enqueue requests_sent "unknown"))
      in
      reader, writer
    in
    let%bind working_dir = Sys.getcwd () in
    let%bind client, nvim =
      let client = Client.create ~name:"test-client" ~on_error:`Raise in
      Private.attach_client
        ~wrap_connection
        client
        (Embed
           { prog = Private.neovim_path
           ; args = [ "--headless"; "-n"; "--embed"; "--clean" ]
           ; working_dir
           ; env = `Extend (isolated_nvim_env_vars ~working_dir)
           })
      >>| ok_exn
    in
    let%bind () =
      match create_internal_augroup with
      | false -> return ()
      | true -> set_buffer_local_rpc_keymap client >>| ok_exn
    in
    Queue.clear requests_sent;
    let%bind () = Client.close client in
    print_s [%sexp (Queue.to_list requests_sent : string list)];
    let%bind (_ : Unix.Exit_or_signal.t) = Process.wait nvim in
    return ())
;;

let%expect_test "[close] only deletes the internal augroup if it was created" =
  let%bind () = print_requests_sent_during_close ~create_internal_augroup:false in
  [%expect {| (nvim_input) |}];
  let%bind () = print_requests_sent_during_close ~create_internal_augroup:true in
  [%expect {| (nvim_del_augroup_by_id nvim_input) |}];
  return ()
;;

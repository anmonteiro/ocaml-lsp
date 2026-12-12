open Test.Import
module Configurations = Ocaml_lsp_server.Custom_request.Merlin_configurations

let fake_ocaml_merlin_exe () =
  let cwd = Sys.getcwd () in
  [ "fake_ocaml_merlin/fake_ocaml_merlin.exe"
  ; "../../../_build/default/ocaml-lsp-server/test/e2e-new/fake_ocaml_merlin/fake_ocaml_merlin.exe"
  ; "_build/default/ocaml-lsp-server/test/e2e-new/fake_ocaml_merlin/fake_ocaml_merlin.exe"
  ]
  |> List.map ~f:(Filename.concat cwd)
  |> List.find ~f:Sys.file_exists
  |> Option.value_exn
;;

let extra_env ?(root = Sys.getcwd ()) protocol =
  let executable = fake_ocaml_merlin_exe () in
  let path =
    Filename.dirname executable ^ ":" ^ Option.value_exn (Sys.getenv_opt "PATH")
  in
  [ "OCAMLLSP_PROJECT_BUILD_SYSTEM=" ^ Filename.basename executable
  ; "OCAMLLSP_PROJECT_ROOT=" ^ root
  ; "FAKE_OCAML_MERLIN_EXE=" ^ executable
  ; "FAKE_OCAML_MERLIN_PROTOCOL=" ^ protocol
  ; "PATH=" ^ path
  ]
;;

let request client uri =
  let text_document = TextDocumentIdentifier.create ~uri in
  let params =
    Configurations.Request_params.create ~text_document
    |> Configurations.Request_params.yojson_of_t
    |> Jsonrpc.Structured.t_of_yojson
    |> Option.some
  in
  Client.request
    client
    (Lsp.Client_request.UnknownRequest { meth = Configurations.meth; params })
;;

let print_error request =
  let* result = Fiber.collect_errors (fun () -> request) in
  match result with
  | Error [ { Exn_with_backtrace.exn = Jsonrpc.Response.Error.E error; _ } ] ->
    Printf.printf "%s\n" error.message;
    Fiber.return ()
  | Error errors -> Fiber.reraise_all errors
  | Ok response ->
    Test.print_result response;
    Fiber.return ()
;;

let source = "let value = 1"

let%expect_test "plural and exclusive configuration sets" =
  let run protocol =
    Helpers.test ~extra_env:(extra_env protocol) source (fun client ->
      let+ response = request client Helpers.uri in
      Test.print_result response)
  in
  run "plural";
  run "exclusive";
  [%expect
    {|
    [
      { "mode": "ocaml", "isDefault": true },
      { "mode": "melange", "isDefault": false }
    ]
    [ { "mode": "melange", "isDefault": false } ]
    |}]
;;

let%expect_test "old Dune falls back only on the exact unsupported response" =
  Helpers.test ~extra_env:(extra_env "legacy") source (fun client ->
    let+ response = request client Helpers.uri in
    Test.print_result response);
  [%expect {| [ { "mode": null, "isDefault": true } ] |}]
;;

let%expect_test "invalid plural responses do not synthesize a default" =
  let run protocol =
    Helpers.test ~extra_env:(extra_env protocol) source (fun client ->
      print_error (request client Helpers.uri))
  in
  run "malformed";
  run "empty";
  run "error";
  [%expect
    {|
    A tagged configuration response was expected, instead got: "malformed"
    Empty configuration response
    configuration failed
    |}]
;;

let%expect_test "concurrent documents receive their own response" =
  let uri_a = DocumentUri.of_path "a.ml" in
  let uri_b = DocumentUri.of_path "b.ml" in
  let on_notification, _ = Test.drain_diagnostics () in
  let handler = Client.Handler.make ~on_notification () in
  Test.run_initialized ~handler ~extra_env:(extra_env "by-path") (fun client ->
    let settings = `Assoc [ "diagnostics_delay", `Float 10.0 ] in
    let* () = Client.notification client (ChangeConfiguration { settings }) in
    let open_document uri =
      let textDocument =
        TextDocumentItem.create
          ~uri
          ~languageId:(LanguageKind.Other "ocaml")
          ~version:0
          ~text:source
      in
      Client.notification
        client
        (TextDocumentDidOpen (DidOpenTextDocumentParams.create ~textDocument))
    in
    let* () = open_document uri_a in
    let* () = open_document uri_b in
    let* response_a, response_b =
      Fiber.fork_and_join
        (fun () -> request client uri_a)
        (fun () -> request client uri_b)
    in
    Test.print_result response_a;
    Test.print_result response_b;
    Test.exit_client client);
  [%expect
    {|
    [ { "mode": "a", "isDefault": true } ]
    [ { "mode": "b", "isDefault": true } ]
    |}]
;;

let%expect_test "configuration lookup canonicalizes a symlinked document" =
  let dir = Test.temp_dir "configuration-symlink" in
  let original = Filename.concat dir "original.ml" in
  let link = Filename.concat dir "link.ml" in
  Test.write_file original source;
  Unix.symlink original link;
  let uri = DocumentUri.of_path link in
  let on_notification, _ = Test.drain_diagnostics () in
  let handler = Client.Handler.make ~on_notification () in
  (Test.run_initialized ~cwd:dir ~handler ~extra_env:(extra_env ~root:dir "by-path")
   @@ fun client ->
   let* () = Test.open_document ~client ~uri ~source () in
   let* response = request client uri in
   Test.print_result response;
   Test.exit_client client);
  [%expect {| [ { "mode": "original", "isDefault": true } ] |}]
;;

let%expect_test "missing counterparts do not imply a file can be created" =
  let run protocol =
    let dir = Test.temp_dir ("missing-counterpart-" ^ protocol) in
    let path = Filename.concat dir "main.ml" in
    Test.write_file path source;
    let uri = DocumentUri.of_path path in
    let on_notification, diagnostics = Test.drain_diagnostics () in
    let handler = Client.Handler.make ~on_notification () in
    Test.run_initialized ~cwd:dir ~handler ~extra_env:(extra_env ~root:dir protocol)
    @@ fun client ->
    let* () = Test.open_document ~client ~uri ~source () in
    let* response =
      Test.custom_request
        client
        "ocamllsp/switchImplIntf"
        (`List [ DocumentUri.yojson_of_t uri ])
    in
    let basenames =
      Yojson.Safe.Util.to_list response
      |> List.map ~f:(fun path ->
        Yojson.Safe.Util.to_string path
        |> DocumentUri.of_string
        |> DocumentUri.to_path
        |> Filename.basename)
    in
    Printf.printf
      "%s: %s\n"
      protocol
      (match basenames with
       | [] -> "<none>"
       | basenames -> String.concat basenames ~sep:", ");
    let* () = Fiber.Ivar.read diagnostics in
    Test.shutdown_client client
  in
  run "plural";
  run "divergent-suffixes";
  [%expect
    {|
    plural: <none>
    divergent-suffixes: <none>
    |}]
;;

let%expect_test "exact counterparts are unioned by mode" =
  let dir = Test.temp_dir "counterparts" in
  let path name = Filename.concat dir name in
  List.iter [ "main.ml"; "main.ocaml.mli"; "main.melange.mli" ] ~f:(fun name ->
    Test.write_file (path name) "let value = 1\n");
  let uri = DocumentUri.of_path (path "main.ml") in
  let on_notification, diagnostics = Test.drain_diagnostics () in
  let handler = Client.Handler.make ~on_notification () in
  (Test.run_initialized ~cwd:dir ~handler ~extra_env:(extra_env ~root:dir "counterparts")
   @@ fun client ->
   let switch () =
     Test.custom_request
       client
       "ocamllsp/switchImplIntf"
       (`List [ DocumentUri.yojson_of_t uri ])
   in
   let* closed = switch () in
   let* () = Test.open_document ~client ~uri ~source () in
   let* response = switch () in
   assert (Yojson.Safe.equal closed response);
   let basenames =
     Yojson.Safe.Util.to_list response
     |> List.map ~f:(fun path ->
       Yojson.Safe.Util.to_string path
       |> DocumentUri.of_string
       |> DocumentUri.to_path
       |> Filename.basename)
   in
   List.iter basenames ~f:print_endline;
   let* () = Fiber.Ivar.read diagnostics in
   Test.shutdown_client client);
  [%expect
    {|
    main.ocaml.mli
    main.melange.mli
    |}]
;;

let%expect_test "legacy counterpart lookup starts from the symlink target" =
  let dir = Test.temp_dir "counterpart-symlink" in
  let original = Filename.concat dir "original.ml" in
  let interface = Filename.concat dir "original.mli" in
  let link = Filename.concat dir "link.ml" in
  Test.write_file original source;
  Test.write_file interface "val value : int\n";
  Unix.symlink original link;
  let uri = DocumentUri.of_path link in
  let on_notification, diagnostics = Test.drain_diagnostics () in
  let handler = Client.Handler.make ~on_notification () in
  (Test.run_initialized ~handler ~extra_env:(extra_env ~root:dir "legacy")
   @@ fun client ->
   let* () = Test.open_document ~client ~uri ~source () in
   let* response =
     Test.custom_request
       client
       "ocamllsp/switchImplIntf"
       (`List [ DocumentUri.yojson_of_t uri ])
   in
   let counterpart =
     Yojson.Safe.Util.to_list response
     |> List.map ~f:Yojson.Safe.Util.to_string
     |> List.hd_exn
     |> DocumentUri.of_string
     |> DocumentUri.to_path
   in
   Printf.printf
     "original interface: %b\n"
     (String.equal counterpart (Unix.realpath interface));
   let* () = Fiber.Ivar.read diagnostics in
   Test.exit_client client);
  [%expect {| original interface: true |}]
;;

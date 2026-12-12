open Import
open Fiber.O

let capability = "handleSwitchImplIntf", `Bool true
let meth = "ocamllsp/switchImplIntf"

(** see the spec for [ocamllsp/switchImplIntf] *)
let switch (state : State.t) merlin_doc uri =
  let+ configurations =
    match merlin_doc with
    | None ->
      let config = Merlin_config.DB.get state.merlin_config uri in
      let+ result =
        Fiber.finalize
          (fun () -> Merlin_config.configurations config)
          ~finally:(fun () -> Merlin_config.destroy config)
      in
      (match result with
       | Ok configurations -> configurations
       | Error messages ->
         Jsonrpc.Response.Error.raise
           (Jsonrpc.Response.Error.make
              ~code:RequestFailed
              ~message:(String.concat ~sep:"\n" messages)
              ()))
    | Some merlin ->
      let+ { Document.Merlin.configurations; _ } =
        Document.Merlin.configuration_context_exn merlin
      in
      configurations
  in
  Document.get_impl_intf_counterparts_for_configurations merlin_doc configurations uri
  |> Json.yojson_of_list Uri.yojson_of_t
;;

let on_request ~(params : Jsonrpc.Structured.t option) (state : State.t) =
  match params with
  | Some (`List [ json_uri ]) ->
    let uri = DocumentUri.t_of_yojson json_uri in
    (match Document_store.get_opt state.store uri with
     | Some doc ->
       (match Document.kind doc with
        | `Merlin merlin_doc -> switch state (Some merlin_doc) uri
        | `Other ->
          Jsonrpc.Response.Error.raise
            (Jsonrpc.Response.Error.make
               ~code:InvalidRequest
               ~message:
                 "Document with this URI is not supported by ocamllsp/switchImplIntf"
               ~data:(`Assoc [ "param", (json_uri :> Json.t) ])
               ()))
     | None -> switch state None uri)
  | Some json ->
    Jsonrpc.Response.Error.raise
      (Jsonrpc.Response.Error.make
         ~code:InvalidRequest
         ~message:"The input parameter for ocamllsp/switchImplIntf is invalid"
         ~data:(`Assoc [ "param", (json :> Json.t) ])
         ())
  | None ->
    Jsonrpc.Response.Error.raise
      (Jsonrpc.Response.Error.make
         ~code:InvalidRequest
         ~message:"ocamllsp/switchImplIntf must receive param: DocumentUri.t"
         ())
;;

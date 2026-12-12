open Import
open Fiber.O

let position_of_offset source offset =
  let (`Logical (line, character)) = Msource.get_logical source (`Offset offset) in
  Position.of_logical ~line ~character
;;

let compare_text_edit (a : TextEdit.t) (b : TextEdit.t) =
  match Range.compare a.range b.range with
  | 0 -> String.compare a.newText b.newText
  | ordering -> ordering
;;

let is_parenthesized source ~start_offset ~end_offset =
  end_offset - start_offset >= 3
  && Char.equal source.[start_offset] '('
  && Char.equal source.[end_offset - 1] ')'
;;

(* Merlin includes the syntactically required parentheses in symbolic operator
   locations. Rename only the operator so that clients do not use the
   parentheses as part of its name. *)
let identifier_range source (range : Range.t) =
  let (`Offset start_offset) = Msource.get_offset source (Position.logical range.start) in
  let (`Offset end_offset) = Msource.get_offset source (Position.logical range.end_) in
  let source_text = Msource.text source in
  match is_parenthesized source_text ~start_offset ~end_offset with
  | false -> range
  | true ->
    let rec skip_whitespace_forward offset =
      if offset < end_offset - 1 && Char.is_whitespace source_text.[offset]
      then skip_whitespace_forward (offset + 1)
      else offset
    in
    let operator_start = skip_whitespace_forward (start_offset + 1) in
    let rec skip_whitespace_backward offset =
      if operator_start < offset && Char.is_whitespace source_text.[offset - 1]
      then skip_whitespace_backward (offset - 1)
      else offset
    in
    let operator_end = skip_whitespace_backward (end_offset - 1) in
    let rec contains_only_operator_characters offset =
      offset = operator_end
      || (Ocaml_operator.is_symbolic_character source_text.[offset]
          && contains_only_operator_characters (offset + 1))
    in
    if operator_start < operator_end && contains_only_operator_characters operator_start
    then
      { Range.start = position_of_offset source operator_start
      ; end_ = position_of_offset source operator_end
      }
    else range
;;

let request_failed message =
  Jsonrpc.Response.Error.raise
    (Jsonrpc.Response.Error.make ~code:RequestFailed ~message ())
;;

let configured_values ~operation results =
  match Document.Merlin.all_results ~name:operation results with
  | Ok values -> values
  | Error error -> Jsonrpc.Response.Error.raise error
;;

(* A generated declaration can have the same logical coordinates in every
   mode. Validate before comparing edits; dropping it would rename only uses. *)
let rename_targets merlin ~uri ~position ~scope =
  let* { Document.Merlin.configurations; _ } =
    Document.Merlin.configuration_context_exn merlin
  in
  let command =
    Query_protocol.Occurrences (`Ident_at (Position.logical position), scope)
  in
  Document.Merlin.with_configurations
    ~name:"rename"
    merlin
    ~configurations
    (fun _ pipeline ->
       let occurrences, _ = Query_commands.dispatch pipeline command in
       List.map occurrences ~f:(Source_path.occurrence ~document_uri:uri pipeline)
       |> Option.all)
;;

let prepare
      (state : State.t)
      { PrepareRenameParams.textDocument = { uri }; position; workDoneToken = _ }
  =
  let doc = Document_store.get state.store uri in
  match Document.kind doc with
  | `Other -> Fiber.return None
  | `Merlin merlin ->
    let+ results = rename_targets merlin ~uri ~position ~scope:`Buffer in
    let source = Document.source doc in
    let ranges =
      configured_values ~operation:"prepare rename" results
      |> List.map ~f:(fun (configuration, targets) ->
        let range =
          Option.bind targets ~f:(fun targets ->
            List.find_map targets ~f:(fun ({ Location.range; _ } : Location.t) ->
              let range = identifier_range source range in
              Option.some_if
                (Lsp.Range.contains_position range position ~inclusive_end:true)
                range))
        in
        configuration, range)
    in
    (match ranges with
     | [] -> None
     | (_, None) :: _ -> None
     | (_, Some first) :: rest ->
       if
         List.for_all rest ~f:(function
           | _, Some range -> Poly.equal range first
           | _, None -> false)
       then Some first
       else request_failed "The applicable modes produced different rename ranges")
;;

let workspace_edit_of_locations ~document_changes ~documents ~new_name locations =
  let edits =
    List.fold_left
      locations
      ~init:(Map.empty (module Uri))
      ~f:(fun acc ({ Location.uri; range } : Location.t) ->
        Map.add_multi acc ~key:uri ~data:range)
    |> Map.mapi ~f:(fun ~key:doc_uri ~data:ranges ->
      let source =
        match Map.find documents doc_uri with
        | Some document -> Document.source document
        | None ->
          let source_path = Uri.to_path doc_uri in
          (match Fs_io.read_file source_path with
           | Ok text -> Msource.make text
           | Error _ | (exception (Sys_error _ | Unix.Unix_error _)) ->
             request_failed ("Cannot read rename target: " ^ source_path))
      in
      List.map ranges ~f:(fun range ->
        let edit =
          let range = identifier_range source range in
          TextEdit.create ~range ~newText:new_name
        in
        match edit.range.start with
        | { character = 0; _ } -> edit
        | pos ->
          let (`Offset index) =
            let mpos = Position.logical pos in
            Msource.get_offset source mpos
          in
          assert (index > 0)
          (* [index = 0] if we pass [`Logical (1, 0)], but we handle the case
              when [character = 0] in a separate matching branch *);
          let source_txt = Msource.text source in
          (* TODO: handle record field puning *)
          (match source_txt.[index - 1] with
           | '~' (* the occurrence is a named argument *)
           | '?' (* is an optional argument *) ->
             let empty_range_at_occur_end =
               let occur_end_pos = edit.range.end_ in
               { edit.range with start = occur_end_pos }
             in
             TextEdit.create ~range:empty_range_at_occur_end ~newText:(":" ^ new_name)
           | _ -> edit))
      |> List.stable_dedup ~compare:compare_text_edit)
  in
  if document_changes
  then (
    let documentChanges =
      Map.to_alist edits
      |> List.map ~f:(fun (uri, edits) ->
        let textDocument =
          let version = Map.find documents uri |> Option.map ~f:Document.version in
          OptionalVersionedTextDocumentIdentifier.create ~uri ?version ()
        in
        let edits = List.map edits ~f:(fun e -> `TextEdit e) in
        `TextDocumentEdit (TextDocumentEdit.create ~textDocument ~edits))
    in
    WorkspaceEdit.create ~documentChanges ())
  else (
    let changes = Map.to_alist edits in
    WorkspaceEdit.create ~changes ())
;;

let rename (state : State.t) { RenameParams.textDocument = { uri }; position; newName; _ }
  =
  let doc = Document_store.get state.store uri in
  match Document.kind doc with
  | `Other -> Fiber.return (WorkspaceEdit.create ())
  | `Merlin merlin ->
    let documents =
      Document_store.fold
        state.store
        ~init:(Map.empty (module Uri))
        ~f:(fun document documents ->
          let uri = Document.uri document |> Source_path.uri in
          Map.set documents ~key:uri ~data:document)
    in
    let+ results = rename_targets merlin ~uri ~position ~scope:`Renaming in
    let document_changes =
      Capabilities.workspace_edit_document_changes (State.client_capabilities state)
    in
    let edits =
      configured_values ~operation:"rename" results
      |> List.map ~f:(fun (configuration, targets) ->
        let locations =
          match targets with
          | Some locations -> locations
          | None -> request_failed "Cannot rename a generated or stale occurrence"
        in
        let edit =
          workspace_edit_of_locations
            ~document_changes
            ~documents
            ~new_name:newName
            locations
        in
        configuration, edit)
    in
    (match edits with
     | [] -> WorkspaceEdit.create ()
     | (_, first) :: rest ->
       if List.for_all rest ~f:(fun (_, edit) -> Poly.equal edit first)
       then first
       else request_failed "The applicable modes produced different rename targets")
;;

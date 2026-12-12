open Import
module Misc = Ocaml_utils.Misc

let canonicalize path =
  let path = Misc.canonicalize_filename path in
  let rec resolve_existing_parent path missing =
    match Unix.realpath path with
    | resolved -> List.fold_left missing ~init:resolved ~f:Filename.concat
    | exception Unix.Unix_error ((Unix.ENOENT | ENOTDIR), _, _) ->
      let parent = Filename.dirname path in
      if String.equal parent path
      then path
      else resolve_existing_parent parent (Filename.basename path :: missing)
    | exception Unix.Unix_error _ -> path
  in
  resolve_existing_parent path []
;;

let of_path path =
  if Filename.is_relative path then Uri.of_path path else Uri.of_path (canonicalize path)
;;

let uri uri =
  let path = Uri.to_path uri in
  if Filename.is_relative path && not (Sys.file_exists path) then uri else of_path path
;;

let location ({ Location.uri = source_uri; range } : Location.t) =
  { Location.uri = uri source_uri; range }
;;

(* When the preprocessor prepends a prologue to the unmodified buffer,
   even a name repeated at the same column is not an authored location. *)
let source_start pipeline =
  let raw = Msource.text (Mpipeline.raw_source pipeline) in
  let input = Msource.text (Mpipeline.input_source pipeline) in
  let offset = String.length input - String.length raw in
  if offset > 0 && String.is_suffix input ~suffix:raw then offset else 0
;;

(* A text preprocessor can emit bindings before a line directive. Their
   logical positions overlap the buffer, but their byte offsets refer to the
   preprocessor output. Compare the spelling at both positions. *)
let is_source_location pipeline =
  let raw = Mpipeline.raw_source pipeline in
  let input = Mpipeline.input_source pipeline in
  if raw == input
  then fun _ -> true
  else (
    let lines = Msource.text raw |> String.split ~on:'\n' |> Array.of_list in
    let input = Msource.text input in
    let start = source_start pipeline in
    fun ({ loc_start; loc_end; loc_ghost } : Loc.t) ->
      let line = loc_start.pos_lnum - 1 in
      let column = loc_start.pos_cnum - loc_start.pos_bol in
      let len = loc_end.pos_cnum - loc_start.pos_cnum in
      (not loc_ghost)
      && line >= 0
      && line < Array.length lines
      && loc_start.pos_lnum = loc_end.pos_lnum
      && loc_start.pos_cnum >= start
      && loc_end.pos_cnum <= String.length input
      && len > 0
      && column >= 0
      && column + len <= String.length lines.(line)
      && String.is_substring_at
           lines.(line)
           ~pos:column
           ~substring:(String.sub input ~pos:loc_start.pos_cnum ~len))
;;

let occurrence ~document_uri pipeline =
  let current = uri document_uri in
  let is_source = is_source_location pipeline in
  let paths = Hashtbl.create (module String) in
  let target = function
    | "" -> Some current
    | path ->
      Hashtbl.find_or_add paths path ~default:(fun () ->
        let target = of_path path in
        Option.some_if (Uri.equal current target || Sys.file_exists path) target)
  in
  fun ({ loc; is_stale } : Query_protocol.occurrence) ->
    if is_stale
    then None
    else
      let open Option.O in
      let* uri = target loc.loc_start.pos_fname in
      if Uri.equal current uri && not (is_source loc)
      then None
      else Some { Location.uri; range = Range.of_loc loc }
;;

let deduplicate_locations locations =
  let seen = Hashtbl.Poly.create () in
  List.filter locations ~f:(fun ({ Location.uri; range } : Location.t) ->
    match Hashtbl.add seen ~key:(uri, range) ~data:() with
    | `Ok -> true
    | `Duplicate -> false)
;;

open Import

val canonicalize : string -> string
val of_path : string -> Uri.t
val uri : Uri.t -> Uri.t
val location : Location.t -> Location.t

(** Byte offset of the original buffer after a generated prologue, or zero. *)
val source_start : Mpipeline.t -> int

(** Check single-line names and tokens in the current document, not other files. *)
val is_source_location : Mpipeline.t -> Loc.t -> bool

val occurrence
  :  document_uri:Uri.t
  -> Mpipeline.t
  -> Query_protocol.occurrence
  -> Location.t option

val deduplicate_locations : Location.t list -> Location.t list

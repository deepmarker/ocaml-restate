(** JSON text of the values that ocaml-protoc-plugin's [to_json] writes and its
    [from_json] reads. *)

val to_string : Runtime.Json.t -> string

(** Raises [Failure] when the text is not JSON, or has an integer beyond 2^53 written
    as a number, which would have been rounded: the protobuf JSON mapping writes 64-bit
    integers as strings. *)
val of_string : string -> Runtime.Json.t

open Core
open Async
module Protocol = Protocol.Dev.Restate.Service.Protocol

module IO : sig
  type (_, _) t =
    | JSON : 'a Jsont.t -> ('a, [ `JSON ]) t
    | TEXT :
        { to_string : 'a -> string
        ; of_string : string -> 'a
        }
        -> ('a, [ `JSON ]) t
    | PB :
        { to_proto : 'a -> Runtime.Writer.t
        ; from_proto : Runtime.Reader.t -> ('a, Runtime.PResult.error) result
        }
        -> ('a, [ `PB ]) t
    | PBJSON :
        { to_json : 'a -> Runtime.Json.t
        ; from_json : Runtime.Json.t -> ('a, Runtime.PResult.error) result
        ; schema : Jsont.json option
        }
        -> ('a, [ `JSON ]) t

  val json : 'a Jsont.t -> ('a, [ `JSON ]) t

  (** [text ~to_string ~of_string] is a JSON payload written and read by
      the caller's own codec, for values whose JSON description is not a
      [Jsont.t] (the manifest then advertises no schema). *)
  val text : to_string:('a -> string) -> of_string:(string -> 'a) -> ('a, [ `JSON ]) t

  val pb
    :  ('a -> Runtime.Writer.t)
    -> (Runtime.Reader.t -> ('a, Runtime.PResult.error) result)
    -> ('a, [ `PB ]) t

  (** [pb_json to_json from_json] uses the canonical protobuf JSON
      mapping, as produced by ocaml-protoc-plugin's generated
      [to_json]/[from_json]. [schema] is advertised in the endpoint
      manifest so tooling (e.g. the Restate UI) can describe the
      payload. *)
  val pb_json
    :  ?options:Ocaml_protoc_plugin.Json_options.t
    -> ?schema:Jsont.json
    -> (Ocaml_protoc_plugin.Json_options.t -> 'a -> Runtime.Json.t)
    -> (Runtime.Json.t -> ('a, Runtime.PResult.error) result)
    -> ('a, [ `JSON ]) t

  val content_type : (_, _) t -> string
  val construct : ('a, _) t -> 'a -> string
  val destruct : ('a, _) t -> string -> 'a
end

module RunContext : sig
  type t

  val create : unit -> t
end

module Block : sig
  type t =
    | Block :
        { enc : ('a, 'b) IO.t
        ; f : RunContext.t -> ('a, Protocol.Failure.t) result Deferred.t
        ; iv : ('a, Protocol.Failure.t) result Or_error.t Ivar.t
        ; name : string option
        }
        -> t
end

module Syscall : sig
  type t =
    | Sleep of
        { duration : Time_ns.Span.t
        ; iv : unit Or_error.t Ivar.t
        ; name : string option
        }
    | Run of Block.t
end

module Context : sig
  type 'a t

  val create : Syscall.t Pipe.Writer.t -> 'a -> 'a t
  val cfg : 'a t -> 'a
end

module Handler : sig
  type ('ctx, 'ty, 'i, 'o, 'e) handler =
    { name : string
    ; doc : string
    ; meta : (string, string) List.Assoc.t
    ; ty : 'ty Endpoint.Handler.typ
    ; f : 'ctx Context.t -> 'i -> ('o, Protocol.Failure.t) result Deferred.t
    ; input : ('i, 'e) IO.t
    ; output : ('o, 'e) IO.t
    }

  type ('ctx, 'ty) t = H : ('ctx, 'ty, _, _, _) handler -> ('ctx, 'ty) t

  val pack : ('ctx, 'ty, _, _, _) handler -> ('ctx, 'ty) t

  val create
    :  ?meta:(string, string) Base.List.Assoc.t
    -> name:string
    -> doc:string
    -> ty:'ty Endpoint.Handler.typ
    -> input:('i, 'e) IO.t
    -> output:('o, 'e) IO.t
    -> f:('ctx Context.t -> 'i -> ('o, Protocol.Failure.t) result Deferred.t)
    -> unit
    -> ('ctx, 'ty, 'i, 'o, 'e) handler
end

(** Raised by {!sleep} and {!run}, and the error of {!run_or_error}, when the
    invocation is cancelled.

    A cancellation reaches the steps and timers that are waited for when it comes,
    or else the next one. Those after run as usual, for the handler to undo what it
    did. A handler without any runs to its end. The body of a step under way is not
    interrupted: its result is dropped.

    A cancelled invocation is not retried: unless its handler returns a value or a
    terminal failure, it ends with failure 409, "cancelled". *)
exception Cancelled

val sleep : _ Context.t -> Time_ns.Span.t -> unit Deferred.t

val run
  :  ?name:string
  -> _ Context.t
  -> enc:('a, 'b) IO.t
  -> f:(unit -> ('a, Protocol.Failure.t) result Deferred.t)
  -> ('a, Protocol.Failure.t) result Deferred.t

val run_or_error
  :  ?name:string
  -> _ Context.t
  -> enc:('a, 'b) IO.t
  -> f:(unit -> 'a Deferred.Or_error.t)
  -> 'a Deferred.Or_error.t

type 'ctx ty =
  | Service of ('ctx, [ `Shared ]) Handler.t String.Map.t
  | Object of
      { shared : ('ctx, [ `Shared ]) Handler.t String.Map.t
      ; exclusive : ('ctx, [ `Exclusive ]) Handler.t String.Map.t
      }
  | Workflow of
      { entrypoint : ('ctx, [ `Workflow ]) Handler.t
      ; shared : ('ctx, [ `Shared ]) Handler.t String.Map.t
      }

type t =
  | S :
      { name : string
      ; doc : string
      ; ty : 'ctx ty
      ; ctx : 'ctx
      }
      -> t

val create
  :  name:string
  -> doc:string
  -> handlers:('ctx, [ `Shared ]) Handler.t list
  -> ctx:'ctx
  -> t

val create_object
  :  ?shared:('ctx, [ `Shared ]) Handler.t list
  -> ?exclusive:('ctx, [ `Exclusive ]) Handler.t list
  -> name:string
  -> doc:string
  -> ctx:'ctx
  -> unit
  -> t

val create_workflow
  :  ?shared:('ctx, [ `Shared ]) Handler.t list
  -> name:string
  -> doc:string
  -> entrypoint:('ctx, [ `Workflow ]) Handler.t
  -> ctx:'ctx
  -> unit
  -> t

val description : t -> Endpoint.Service.t

(** [is_terminal_failure f] is whether the failure [f], returned by a handler, ends
    the invocation instead of being retried: a client error (4xx) other than 408 and
    429. *)
val is_terminal_failure : Protocol.Failure.t -> bool

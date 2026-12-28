open Core
open Async
module Protocol = Protocol.Dev.Restate.Service.Protocol

module IO = struct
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

  let construct : type a b. (a, b) t -> a -> string =
    fun t a ->
    match t with
    | JSON enc -> Result.ok_or_failwith (Jsont_bytesrw.encode_string enc a)
    | TEXT { to_string; _ } -> to_string a
    | PB { to_proto; _ } ->
      let x = to_proto a in
      Runtime.Writer.To_bytes.contents x
    | PBJSON { to_json; _ } -> Pb_json.to_string (to_json a)
  ;;

  let destruct : type a b. (a, b) t -> string -> a =
    fun t buf ->
    match t with
    | JSON enc -> Result.ok_or_failwith (Jsont_bytesrw.decode_string enc buf)
    | TEXT { of_string; _ } -> of_string buf
    | PB { from_proto; _ } ->
      let r = Runtime.Reader.create buf in
      Runtime.PResult.ok_exn (from_proto r)
    | PBJSON { from_json; _ } ->
      Runtime.PResult.ok_exn (from_json (Pb_json.of_string buf))
  ;;

  let json jsont = JSON jsont
  let text ~to_string ~of_string = TEXT { to_string; of_string }
  let pb to_proto from_proto = PB { to_proto; from_proto }

  let pb_json
        ?(options = Ocaml_protoc_plugin.Json_options.default)
        ?schema
        to_json
        from_json
    =
    PBJSON { to_json = to_json options; from_json; schema }
  ;;

  let content_type : type a. (_, a) t -> string = function
    | JSON _ | TEXT _ | PBJSON _ -> "application/json"
    | PB _ -> "application/protobuf"
  ;;

  let descr_input : type a. (_, a) t -> Endpoint.Handler.Input.t = function
    | JSON _ | TEXT _ ->
      let content_type = "application/json" in
      Endpoint.Handler.Input.Fields.create ~content_type ~required:false ~schema:None
    | PB _ ->
      let content_type = "application/protobuf" in
      Endpoint.Handler.Input.Fields.create ~content_type ~required:false ~schema:None
    | PBJSON { schema; _ } ->
      let content_type = "application/json" in
      Endpoint.Handler.Input.Fields.create ~content_type ~required:false ~schema
  ;;

  let descr_output : type a. (_, a) t -> Endpoint.Handler.Output.t = function
    | JSON _ | TEXT _ ->
      let content_type = "application/json" in
      Endpoint.Handler.Output.Fields.create
        ~content_type
        ~set_content_type_if_empty:true
        ~schema:None
    | PB _ ->
      let content_type = "application/protobuf" in
      Endpoint.Handler.Output.Fields.create
        ~content_type
        ~set_content_type_if_empty:true
        ~schema:None
    | PBJSON { schema; _ } ->
      let content_type = "application/json" in
      Endpoint.Handler.Output.Fields.create
        ~content_type
        ~set_content_type_if_empty:true
        ~schema
  ;;
end

exception Cancelled

module RunContext = struct
  type t = unit
  (* TODO: add more context when/if needed. *)

  let create () = ()
end

module Block = struct
  type t =
    | Block :
        { enc : ('a, 'b) IO.t
        ; f : RunContext.t -> ('a, Protocol.Failure.t) result Deferred.t
        ; iv : ('a, Protocol.Failure.t) result Or_error.t Ivar.t
        ; name : string option
        }
        -> t

  let create ?name ~enc ~f ~iv () = Block { enc; f; iv; name }
end

module Syscall = struct
  type t =
    | Sleep of
        { duration : Time_ns.Span.t
        ; iv : unit Or_error.t Ivar.t
        ; name : string option
        }
    | Run of Block.t
  (* Replayed in case of errors, can trigger terminal failure, retry
       timeout/number of retries can be configurable *)

  let sleep ?name duration iv = Sleep { duration; iv; name }
  let run block = Run block
end

module Context = struct
  type 'a t =
    { syscalls : Syscall.t Pipe.Writer.t
    ; cfg : 'a
    }
  [@@deriving fields]

  let create syscalls cfg = { syscalls; cfg }
  let cfg { cfg; _ } = cfg
end

module Handler = struct
  (* Needs to be very generic to handle multiple encodings? *)

  (* What context to use to be able to do Run blocks? So far I just
     implemented basic execution with no replay at all. *)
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

  let pack h = H h

  let create ?(meta = []) ~name ~doc ~ty ~input ~output ~f () =
    { name; doc; meta; ty; f; input; output }
  ;;

  let name (H { name; _ }) = name

  let description (H { name; doc; meta; ty; input; output; _ }) =
    let input = IO.descr_input input in
    let output = IO.descr_output output in
    let ty = Endpoint.Handler.P ty in
    Endpoint.Handler.Fields.create ~name ~doc ~meta ~ty ~input ~output
  ;;
end

(* Below are client syscalls (to be called by handlers). *)
let sleep { Context.syscalls; _ } ts =
  let iv = Ivar.create () in
  Pipe.write syscalls (Syscall.sleep ts iv) >>= fun () -> Ivar.read iv >>| ok_exn
;;

(* If f raises, it should return a terminal error. *)
let run ?name { Context.syscalls; _ } ~enc ~f =
  let iv = Ivar.create () in
  let block = Block.create ?name ~enc ~f ~iv () in
  Pipe.write syscalls (Syscall.run block)
  >>= fun () ->
  Ivar.read iv
  >>= function
  | Error err ->
    (* need to raise here, terminal failure. *)
    Error.raise err
  | Ok v -> return v
;;

let run_or_error ?name { Context.syscalls; _ } ~enc ~f =
  let iv = Ivar.create () in
  let f () =
    f ()
    >>| function
    | Error err ->
      Error (Protocol.Failure.make ~code:500 ~message:(Error.to_string_hum err) ())
    | Ok v -> Ok v
  in
  let block = Block.create ?name ~enc ~f ~iv () in
  Pipe.write syscalls (Syscall.run block)
  >>= fun () ->
  Ivar.read iv
  >>= function
  | Error err ->
    (* need to raise here, terminal failure. *)
    Deferred.Or_error.fail err
  | Ok (Error { code; message }) ->
    Deferred.Or_error.error_s [%message "restate error" ~(code : int) ~(message : string)]
  | Ok (Ok v) -> Deferred.Or_error.return v
;;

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
    (* Workflows have one entry point that is called Run and other
           handlers that can run concurrently with Run.*)
[@@deriving variants]

type t =
  | S :
      { name : string
      ; doc : string
      ; ty : 'ctx ty
      ; ctx : 'ctx
      }
      -> t

(* let find_handler t name = *)
(*   match t.ty with *)
(*   | Service hs -> Map.find hs name *)
(*   | Object { shared; exclusive } -> *)
(*     (match Map.find shared name with *)
(*      | Some v -> Some v *)
(*      | None -> Map.find exclusive name) *)
(*   | Workflow { entrypoint; shared } -> *)
(*     (match name with *)
(*      | "run" -> Some entrypoint *)
(*      | _ -> Map.find shared name) *)
(* ;; *)

let make_map =
  List.fold_left ~init:String.Map.empty ~f:(fun a x ->
    Map.set a ~key:(Handler.name x) ~data:x)
;;

let create ~name ~doc ~handlers ~ctx =
  let ty = Service (make_map handlers) in
  S { name; doc; ty; ctx }
;;

let create_object ?(shared = []) ?(exclusive = []) ~name ~doc ~ctx () =
  let shared = make_map shared in
  let exclusive = make_map exclusive in
  let ty = Object { shared; exclusive } in
  S { name; doc; ty; ctx }
;;

let create_workflow ?(shared = []) ~name ~doc ~entrypoint ~ctx () =
  let shared = make_map shared in
  let ty = Workflow { entrypoint; shared } in
  S { name; doc; ty; ctx }
;;

let description (S { name; doc; ty; _ }) =
  let ty, handlers =
    match ty with
    | Service handlers ->
      let handlers =
        Map.fold handlers ~init:[] ~f:(fun ~key:_ ~data a ->
          Handler.description data :: a)
      in
      Endpoint.Service.Service, handlers
    | Object { shared; exclusive } ->
      let handlers =
        Map.fold shared ~init:[] ~f:(fun ~key:_ ~data a -> Handler.description data :: a)
      in
      let handlers =
        Map.fold exclusive ~init:handlers ~f:(fun ~key:_ ~data a ->
          Handler.description data :: a)
      in
      VirtualObject, handlers
    | Workflow { entrypoint; shared } ->
      let handlers =
        Map.fold shared ~init:[] ~f:(fun ~key:_ ~data a -> Handler.description data :: a)
      in
      Workflow, Handler.description entrypoint :: handlers
  in
  Endpoint.Service.Fields.create ~name ~doc ~ty ~handlers
;;

(* A failure a handler returns ends the invocation for good when it is a client
   error: a request that is wrong stays wrong, and retrying it never ends.
   Server errors and the two retry-later codes, 408 and 429, are retried by
   the runtime. (Exceptions are terminal too, as 500s.) *)
let is_terminal_failure { Protocol.Failure.code; _ } =
  code >= 400 && code < 500 && code <> 408 && code <> 429
;;

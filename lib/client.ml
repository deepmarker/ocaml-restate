open Core
open Async
module Httpc = Httpc.Client

let src = Logs.Src.create "restate.client"

module Lo = (val Logs.src_log src : Logs.LOG)

(* One client for the process: it keeps its connections open between calls. An
   invocation lasts as long as its handler, so no limit is set on the answer: callers
   have their own. *)
let client =
  lazy
    (Httpc_async.create
       ~config:
         { Httpc.default_config with
           protocols = [ `Http1 ]
         ; cleartext = Cleartext_anywhere
         ; proxy = No_proxy
         ; max_connections = 1024
         ; response_timeout = Float.infinity
         ; read_timeout = Float.infinity
         }
       ())
;;

(* One segment of a path: a key can have any character, '/' included. *)
let segment = Uri.pct_encode ~component:(`Custom (`Path, "", "/"))

let handler_url
  : type ty. ?key:string -> Uri.t -> ty Endpoint.Handler.typ -> name:string -> string
  =
  fun ?key url ty ~name ->
  let key =
    match key, ty with
    | Some key, _ -> Some key
    | None, (Exclusive | Workflow) -> Some (Uuid.to_string (Uuid_unix.create ()))
    | None, Shared -> None
  in
  String.rstrip (Uri.to_string url) ~drop:(Char.equal '/')
  :: List.map (Option.to_list key @ [ name ]) ~f:segment
  |> String.concat ~sep:"/"
;;

let invoke ?idempotency_key ?key url (h : _ Service.Handler.handler) input =
  Deferred.Or_error.try_with_join
  @@ fun () ->
  let headers =
    ("content-type", Service.IO.content_type h.input)
    :: Option.value_map idempotency_key ~default:[] ~f:(fun key ->
      [ "idempotency-key", key ])
  in
  let url = handler_url ?key url h.ty ~name:h.name in
  let body = Service.IO.construct h.input input in
  Lo.debug (fun m -> m "-> POST %s" url);
  Httpc_async.request (force client) ~headers ~body:(String body) `POST url
  >>| function
  | Error err -> Or_error.error_string (Httpc_async.error_to_string err)
  | Ok { status; body; _ } ->
    Lo.debug (fun m -> m "<- %d" status);
    if status >= 200 && status < 300
    then Or_error.try_with (fun () -> Service.IO.destruct h.output body)
    else Or_error.errorf "%d: %s" status body
;;

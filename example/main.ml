open Core
open Async
open Restate
open Service

(* A service with a durable step and a durable timer, and calls to it. *)

let int = IO.json Jsont.int

let succ =
  Handler.create
    ~name:"succ"
    ~doc:"The next integer, computed in a durable step"
    ~ty:Endpoint.Handler.shared
    ~input:int
    ~output:int
    ~f:(fun ctx x -> run ctx ~enc:int ~f:(fun () -> Deferred.Result.return (x + 1)))
    ()
;;

let succ_later =
  Handler.create
    ~name:"succ_later"
    ~doc:"The next integer, after a durable one-second timer"
    ~ty:Endpoint.Handler.shared
    ~input:int
    ~output:int
    ~f:(fun ctx x ->
      sleep ctx (Time_ns.Span.of_int_sec 1) >>= fun () -> Deferred.Result.return (x + 1))
    ()
;;

let service =
  create
    ~name:"Example"
    ~doc:"Example service"
    ~handlers:[ Handler.pack succ; Handler.pack succ_later ]
    ~ctx:()
;;

let set_up_logs verbose =
  Logs.set_reporter (Logs.format_reporter ());
  Logs.set_level (Some (if verbose then Debug else Info))
;;

let verbose = Command.Param.(flag "v" no_arg ~doc:" Log every message")

let serve =
  Command.async
    ~summary:"Serve the example, to be registered with Restate"
    (let%map_open.Command verbose
     and port = flag "p" (optional_with_default 9998 int) ~doc:"INT Port to listen on" in
     fun () ->
       set_up_logs verbose;
       SDK.create ~port [ service ]
       >>= fun sdk -> Tcp.Server.close_finished_and_handlers_determined (SDK.srv sdk))
;;

let call =
  Command.async_or_error
    ~summary:"Call both handlers through Restate"
    (let%map_open.Command verbose
     and url =
       flag
         "url"
         (optional_with_default "http://localhost:8080" string)
         ~doc:"URL Restate's ingress"
     and x = anon ("INT" %: int) in
     fun () ->
       set_up_logs verbose;
       let url = Uri.of_string (url ^ "/Example") in
       Deferred.Or_error.List.iter ~how:`Sequential [ succ; succ_later ] ~f:(fun h ->
         Client.invoke url h x
         >>|? fun result -> printf "%s %d = %d\n" h.name x result))
;;

let () =
  Command_unix.run
    (Command.group
       ~summary:"A Restate service in OCaml"
       [ "serve", serve; "call", call ])
;;

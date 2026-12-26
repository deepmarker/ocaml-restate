open Core
open Async
open Restate.Service

(* [Client.invoke] against a server that plays Restate. *)

let handler ty ~input ~output name =
  Handler.create ~name ~doc:"" ~ty ~input ~output ~f:(fun _ _ -> assert false) ()
;;

let int = IO.json Jsont.int
let succ = handler Restate.Endpoint.Handler.shared ~input:int ~output:int "succ"
let add = handler Restate.Endpoint.Handler.exclusive ~input:int ~output:int "add"

(* A payload that is protobuf on the wire: any bytes do here. *)
let proto =
  let bytes =
    IO.pb
      (fun s ->
         let w = Ocaml_protoc_plugin.Writer.init () in
         Ocaml_protoc_plugin.Writer.write_field
           w
           1
           (Ocaml_protoc_plugin.Field.length_delimited s);
         w)
      (fun r ->
         match Ocaml_protoc_plugin.Reader.to_list r with
         | [ (1, Length_delimited { data; offset; length }) ] ->
           Ok (String.sub data ~pos:offset ~len:length)
         | _ -> failwith "not the message")
  in
  handler Restate.Endpoint.Handler.shared ~input:bytes ~output:bytes "proto"
;;

let rec read_head r =
  Reader.read_line r
  >>= function
  | `Eof | `Ok "" -> return []
  | `Ok line -> read_head r >>| List.cons (String.lowercase line)
;;

(* What a server receives, request line first, and what comes of its [reply], after
   which it sends nothing more. *)
let invoke ?idempotency_key ?key handler input reply =
  let received = ref [] in
  let%bind server =
    Tcp.Server.create
      ~on_handler_error:`Ignore
      Tcp.Where_to_listen.of_port_chosen_by_os
      (fun _addr r w ->
         let%bind head = read_head r in
         received := head;
         Writer.write w reply;
         let%bind () = Writer.flushed w in
         Socket.shutdown (Socket.of_fd (Writer.fd w) Socket.Type.tcp) `Send;
         Reader.drain r)
  in
  let url = sprintf "http://127.0.0.1:%d/Test" (Tcp.Server.listening_on server) in
  let%bind result =
    Restate.Client.invoke ?idempotency_key ?key (Uri.of_string url) handler input
  in
  let%map () = Tcp.Server.close server in
  !received, result
;;

let ok body =
  sprintf "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n%s" (String.length body) body
;;

let check_line head line =
  if not (List.mem head line ~equal:String.equal)
  then raise_s [%message "missing from the request" line (head : string list)]
;;

let answers () =
  let%bind head, result = invoke succ 1 (ok "42") ~idempotency_key:"once" in
  [%test_result: int] (ok_exn result) ~expect:42;
  List.iter
    ~f:(check_line head)
    [ "post /test/succ http/1.1"
    ; "content-type: application/json"
    ; "content-length: 1"
    ; "idempotency-key: once"
    ];
  assert (List.exists head ~f:(String.is_prefix ~prefix:"host: 127.0.0.1:"));
  let%map head, result = invoke proto "abc" (ok "\n\x03xyz") in
  check_line head "content-type: application/protobuf";
  [%test_result: string] (ok_exn result) ~expect:"xyz"
;;

let keys () =
  let%bind head, _ = invoke add 1 (ok "42") ~key:"a/b c" in
  check_line head "post /test/a%2fb%20c/add http/1.1";
  let random () =
    let%map head, _ = invoke add 1 (ok "42") in
    List.hd_exn head
  in
  let%bind one = random () in
  let%map other = random () in
  assert (not (String.equal one other))
;;

let bad_answers () =
  Deferred.List.iter
    ~how:`Sequential
    [ "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\n42"
    ; "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\n"
    ; "HTTP/1.1 500 Internal Server Error\r\nContent-Length: 100\r\n\r\nsome"
    ; "HTTP/1.1 500 Internal Server Error\r\nContent-Length: 2\r\n\r\n42"
    ; "HTTP/1.1 302 Found\r\nContent-Length: 2\r\n\r\n42"
    ; "<html>"
    ; ""
    ; ok "<html>"
    ]
    ~f:(fun reply ->
      let%map _, result = invoke succ 1 reply in
      if Or_error.is_ok result then failwithf "%S should be an error" reply ())
;;

let no_server () =
  let%map result = Restate.Client.invoke (Uri.of_string "http://127.0.0.1:1/Test") succ 1 in
  assert (Or_error.is_error result)
;;

let main () =
  let%bind () = answers () in
  let%bind () = keys () in
  let%bind () = bad_answers () in
  no_server ()
;;

let () =
  don't_wait_for
    (match%map Monitor.try_with ~extract_exn:true main with
     | Ok () -> shutdown 0
     | Error exn ->
       eprintf "%s\n" (Exn.to_string exn);
       shutdown 1);
  never_returns (Scheduler.go ())
;;

open Core
open Async
open Restate.Service

(* Cancellation, against a runtime that sends the messages it is told to. *)

type message =
  | Input of int
  | Run_command of int
  | Run_completion of int * int
  | Sleep_command of int
  | Sleep_completion of int
  | Signal of int

let contents = Ocaml_protoc_plugin.Writer.contents

let frame code proto =
  let b = Buffer.create 64 in
  Stdlib.Buffer.add_int64_be b Int64.((of_int code lsl 48) lor of_int (String.length proto));
  Buffer.add_string b proto;
  Buffer.contents b
;;

let start known_entries =
  frame 0x0000 (contents (Protocol.StartMessage.to_proto (Protocol.StartMessage.make ~known_entries ())))
;;

let encode m =
  let open Protocol in
  let value x = Bytes.of_string (Int.to_string x) in
  match m with
  | Input x ->
    InputCommandMessage.(frame 0x0400 (contents (to_proto (make ~value:(value x) ()))))
  | Run_command id ->
    RunCommandMessage.(
      frame 0x0411 (contents (to_proto (make ~result_completion_id:id ()))))
  | Run_completion (id, x) ->
    RunCompletionNotificationMessage.(
      frame
        0x8011
        (contents (to_proto (make ~completion_id:id ~result:(`Value (value x)) ()))))
  | Sleep_command id ->
    SleepCommandMessage.(
      frame 0x040c (contents (to_proto (make ~result_completion_id:id ()))))
  | Sleep_completion id ->
    SleepCompletionNotificationMessage.(
      frame 0x800c (contents (to_proto (make ~completion_id:id ()))))
  | Signal idx ->
    SignalNotificationMessage.(
      frame 0xfbff (contents (to_proto (make ~signal_id:(`Idx idx) ()))))
;;

let decode code proto =
  let open Protocol in
  let r = Ocaml_protoc_plugin.Reader.create proto in
  let text b = Bytes.to_string b in
  match code with
  | 0x0002 -> "retry"
  | 0x0003 -> "end"
  | 0x0005 ->
    (match ProposeRunCompletionMessage.from_proto r with
     | Ok { result_completion_id; result = `Value v } ->
       sprintf "propose %d %s" result_completion_id (text v)
     | _ -> failwith "proposal")
  | 0x0401 ->
    (match OutputCommandMessage.from_proto r with
     | Ok { result = `Value v; _ } -> "output " ^ text v
     | Ok { result = `Failure { code; message }; _ } -> sprintf "failure %d %s" code message
     | _ -> failwith "output")
  | 0x040c -> "sleep"
  | 0x0411 -> "run"
  | code -> failwithf "message %x" code ()
;;

let hour = Time_ns.Span.of_hr 1.
let int = IO.json Jsont.int
let step ctx x = run ctx ~enc:int ~f:(fun () -> Deferred.Result.return x)

let handlers =
  let handler name f =
    Handler.pack
      (Handler.create
         ~name
         ~doc:""
         ~ty:Restate.Endpoint.Handler.shared
         ~input:int
         ~output:int
         ~f
         ())
  in
  let undone ctx =
    match%bind Monitor.try_with ~extract_exn:true (fun () -> sleep ctx hour) with
    | Error Cancelled -> step ctx 7
    | Error exn -> raise exn
    | Ok () -> Deferred.Result.return 0
  in
  [ handler "sleeps" (fun ctx x ->
      let%map () = sleep ctx hour in
      Ok x)
  ; handler "undoes" (fun ctx _ -> undone ctx)
  ; handler "step_then_sleeps" (fun ctx x ->
      match%bind step ctx x with
      | Error _ as err -> return err
      | Ok _ -> undone ctx)
  ; handler "slow_step" (fun ctx x ->
      run ctx ~enc:int ~f:(fun () ->
        let%map () = Clock_ns.after hour in
        Ok x))
  ; handler "or_error" (fun ctx x ->
      let f () = Clock_ns.after hour >>| fun () -> Ok x in
      match%map run_or_error ctx ~enc:int ~f with
      | Ok _ as ok -> ok
      | Error err ->
        Error (Protocol.Failure.make ~code:500 ~message:(Error.to_string_hum err) ()))
  ; handler "no_step" (fun _ x ->
      let%map () = Clock_ns.after (Time_ns.Span.of_ms 50.) in
      if x > 0 then Ok x else Error (Protocol.Failure.make ~code:503 ~message:"busy" ()))
  ]
;;

let chunk s = sprintf "%x\r\n%s\r\n" (String.length s) s

let rec skip_head r =
  match%bind Reader.read_line r with
  | `Ok "" -> Deferred.unit
  | `Ok _ -> skip_head r
  | `Eof -> failwith "no answer"
;;

(* The body of a chunked answer. *)
let body r =
  Pipe.create_reader ~close_on_exception:false (fun w ->
    let rec loop () =
      match%bind Reader.read_line r with
      | `Eof | `Ok "0" -> Deferred.unit
      | `Ok size ->
        let buf = Bytes.create (Int.of_string ("0x" ^ size)) in
        let%bind _ = Reader.really_read r buf in
        let%bind _ = Reader.read_line r in
        let%bind () = Pipe.write w (Bytes.to_string buf) in
        loop ()
    in
    loop ())
;;

let rec split data =
  if String.length data < 8
  then [], data
  else (
    let hdr = Stdlib.String.get_int64_be data 0 in
    let code = Int64.(to_int_exn (hdr lsr 48)) in
    let len = Int64.(to_int_exn (hdr land 0xffff_ffffL)) in
    if String.length data < 8 + len
    then [], data
    else (
      let message = decode code (String.sub data ~pos:8 ~len) in
      let messages, rest = split (String.drop_prefix data (8 + len)) in
      message :: messages, rest))
;;

(* What the handler answers to a [journal], when each message in [then_] is sent as
   the answer it is paired with comes. *)
let invoke port name journal ~then_ =
  let where = Tcp.Where_to_connect.of_host_and_port { host = "127.0.0.1"; port } in
  Tcp.with_connection where (fun _ r w ->
    Writer.writef
      w
      "POST /invoke/Test/%s HTTP/1.1\r\n\
       Host: x\r\n\
       Content-Type: application/vnd.restate.invocation.v5\r\n\
       Transfer-Encoding: chunked\r\n\
       \r\n"
      name;
    let send s = Writer.write w (chunk s) in
    send (String.concat (start (List.length journal) :: List.map journal ~f:encode));
    let%bind () = skip_head r in
    let answers_r = body r in
    let rec loop answers then_ rest = function
      | [] ->
        (match%bind Pipe.read answers_r with
         | `Eof -> return (List.rev answers)
         | `Ok data ->
           let messages, rest = split (rest ^ data) in
           loop answers then_ rest messages)
      | answer :: more ->
        let now, then_ = List.partition_tf then_ ~f:(fun (on, _) -> String.equal on answer) in
        List.iter now ~f:(fun (_, m) -> send (encode m));
        loop (answer :: answers) then_ rest more
    in
    loop [] then_ "" [])
;;

let cancel = Signal 1

let main () =
  let%bind sdk = Restate.SDK.create ~port:0 [ create ~name:"Test" ~doc:"" ~handlers ~ctx:() ] in
  let port = Tcp.Server.listening_on (Restate.SDK.srv sdk) in
  let check what name ?(then_ = []) journal expect =
    match%map
      Clock_ns.with_timeout (Time_ns.Span.of_sec 5.) (invoke port name journal ~then_)
    with
    | `Timeout -> failwithf "%s: the invocation does not end" what ()
    | `Result answers ->
      [%test_result: string list] ~message:what answers ~expect
  in
  let cancelled = [ "failure 409 cancelled"; "end" ] in
  let undone id = [ "run"; sprintf "propose %d 7" id; "output 7"; "end" ] in
  let undoing id = sprintf "propose %d 7" id, Run_completion (id, 7) in
  let on_sleep = [ "sleep", cancel ] in
  let%bind () = check "a timer" "sleeps" [ Input 1 ] ~then_:on_sleep ("sleep" :: cancelled) in
  let%bind () =
    check "a step under way" "slow_step" [ Input 1 ] ~then_:[ "run", cancel ] ("run" :: cancelled)
  in
  let%bind () =
    check "an error, not retried" "or_error" [ Input 1 ] ~then_:[ "run", cancel ] ("run" :: cancelled)
  in
  let%bind () =
    check "steps run after it" "undoes" [ Input 1 ] ~then_:(undoing 1 :: on_sleep) ("sleep" :: undone 1)
  in
  let%bind () = check "no step, a value" "no_step" [ Input 1; cancel ] [ "output 1"; "end" ] in
  let%bind () = check "no step, a retry" "no_step" [ Input 0; cancel ] cancelled in
  let%bind () = check "a retry" "no_step" [ Input 0 ] [ "retry" ] in
  let%bind () = check "before any step" "sleeps" [ Input 1; cancel ] cancelled in
  let%bind () =
    check "other signals" "no_step" [ Input 0; Signal 17 ] [ "retry" ]
  in
  let%bind () =
    check
      "replay: a step done before it"
      "step_then_sleeps"
      [ Input 1; Run_command 0; Run_completion (0, 1); cancel ]
      ~then_:[ undoing 2 ]
      (undone 2)
  in
  let%bind () =
    check
      "replay: a timer that fired after it"
      "undoes"
      [ Input 1; Sleep_command 0; cancel; Sleep_completion 0 ]
      ~then_:[ undoing 1 ]
      (undone 1)
  in
  let%bind () =
    check
      "replay: what was undone"
      "undoes"
      [ Input 1; Sleep_command 0; cancel; Run_command 1; Run_completion (1, 7) ]
      [ "output 7"; "end" ]
  in
  Tcp.Server.close (Restate.SDK.srv sdk)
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

open Core
open Async
module Discovery = Discovery.Dev.Restate.Service.Discovery
module Protocol = Protocol.Dev.Restate.Service.Protocol
module PResult = Runtime.PResult

let src = Logs.Src.create "restate.sdk"

module Lo = (val Logs.src_log src : Logs.LOG)

let handle_discover (req : Httpd_async.request) svcs =
  (* check accept headers *)
  let accepted = Option.value_exn (Navette_kit.Headers.get req.headers "accept") in
  let accepted = String.split accepted ~on:',' in
  let accepted = List.map ~f:String.strip accepted in
  List.iter accepted ~f:(fun x -> Lo.debug (fun m -> m "Client accepts %s" x));
  (* there are several versions of endpoint manifest. *)
  (* Send endpoint manifest *)
  let endp = Endpoint.create svcs in
  let headers = [ "content-type", List.rev accepted |> List.hd_exn ] in
  let js_string = Result.ok_or_failwith (Jsont_bytesrw.encode_string Endpoint.jsont endp) in
  Lo.debug (fun m -> m "%s" js_string);
  Httpd_async.response ~headers 200 (String js_string)
;;

(* Messages exchanged between the SDK and the Server. *)
module Msg = struct
  open Protocol

  type t =
    | Start of StartMessage.t
    | Error of ErrorMessage.t
    | End of EndMessage.t
    | ProposeRunCompletion of ProposeRunCompletionMessage.t
    | InputCommand of InputCommandMessage.t
    | OutputCommand of OutputCommandMessage.t
    | SleepCommand of SleepCommandMessage.t
    | RunCommand of RunCommandMessage.t
    | SleepCompletionNotification of SleepCompletionNotificationMessage.t
    | RunCompletionNotification of RunCompletionNotificationMessage.t
    | SignalNotification of SignalNotificationMessage.t
  [@@deriving variants]

  let pp ppf t =
    match t with
    | ProposeRunCompletion { result_completion_id; _ } ->
      Format.fprintf ppf "ProposeRunCompletion %d" result_completion_id
    | RunCompletionNotification { completion_id; _ } ->
      Format.fprintf ppf "RunCompletion %d" completion_id
    | Start _ -> Format.pp_print_string ppf "Start"
    | Error _ -> Format.pp_print_string ppf "Error"
    | End _ -> Format.pp_print_string ppf "End"
    | InputCommand _ -> Format.pp_print_string ppf "InputCommand"
    | OutputCommand _ -> Format.pp_print_string ppf "OutputCommand"
    | SleepCommand _ -> Format.pp_print_string ppf "SleepCommand"
    | RunCommand _ -> Format.pp_print_string ppf "RunCommand"
    | SleepCompletionNotification _ ->
      Format.pp_print_string ppf "SleepCompletionNotification"
    | SignalNotification { signal_id = `Idx i; _ } -> Format.fprintf ppf "Signal %d" i
    | SignalNotification { signal_id = `Name s; _ } -> Format.fprintf ppf "Signal %s" s
    | SignalNotification { signal_id = `not_set; _ } ->
      Format.pp_print_string ppf "Signal"
  ;;

  let code = function
    | Start _ -> 0x0000
    | Error _ -> 0x0002
    | End _ -> 0x0003
    | ProposeRunCompletion _ -> 0x0005
    | InputCommand _ -> 0x0400
    | OutputCommand _ -> 0x0401
    | SleepCommand _ -> 0x040c
    | RunCommand _ -> 0x0411
    | SleepCompletionNotification _ -> 0x800c
    | RunCompletionNotification _ -> 0x8011
    | SignalNotification _ -> 0xfbff
  ;;

  let of_proto code rd =
    match code with
    | 0x0000 -> Start (StartMessage.from_proto rd |> PResult.ok_exn)
    | 0x0002 -> Error (ErrorMessage.from_proto rd |> PResult.ok_exn)
    | 0x0003 -> End (EndMessage.from_proto rd |> PResult.ok_exn)
    | 0x0005 ->
      ProposeRunCompletion (ProposeRunCompletionMessage.from_proto rd |> PResult.ok_exn)
    | 0x0400 -> InputCommand (InputCommandMessage.from_proto rd |> PResult.ok_exn)
    | 0x0401 -> OutputCommand (OutputCommandMessage.from_proto rd |> PResult.ok_exn)
    | 0x040c -> SleepCommand (SleepCommandMessage.from_proto rd |> PResult.ok_exn)
    | 0x0411 -> RunCommand (RunCommandMessage.from_proto rd |> PResult.ok_exn)
    | 0x800c ->
      SleepCompletionNotification
        (SleepCompletionNotificationMessage.from_proto rd |> PResult.ok_exn)
    | 0x8011 ->
      RunCompletionNotification
        (RunCompletionNotificationMessage.from_proto rd |> PResult.ok_exn)
    | 0xfbff ->
      SignalNotification (SignalNotificationMessage.from_proto rd |> PResult.ok_exn)
    | _ -> raise_s [%message "Msg.of_proto: unknown code" ~(code : int)]
  ;;

  let to_proto = function
    | Start msg -> StartMessage.to_proto msg
    | Error msg -> ErrorMessage.to_proto msg
    | End msg -> EndMessage.to_proto msg
    | ProposeRunCompletion msg -> ProposeRunCompletionMessage.to_proto msg
    | InputCommand msg -> InputCommandMessage.to_proto msg
    | OutputCommand msg -> OutputCommandMessage.to_proto msg
    | SleepCommand msg -> SleepCommandMessage.to_proto msg
    | RunCommand msg -> RunCommandMessage.to_proto msg
    | SleepCompletionNotification msg -> SleepCompletionNotificationMessage.to_proto msg
    | RunCompletionNotification msg -> RunCompletionNotificationMessage.to_proto msg
    | SignalNotification msg -> SignalNotificationMessage.to_proto msg
  ;;

  (* Cannot write packed directly because I cannot name the type in
     advance. *)
  let add_to b msg =
    let contents = Runtime.Writer.contents (to_proto msg) in
    let len = String.length contents in
    let hdr = Int64.((of_int_exn (code msg) lsl 48) lor of_int_exn len) in
    Stdlib.Buffer.add_int64_be b hdr;
    Buffer.add_string b contents
  ;;

  let message_id = function
    | ProposeRunCompletion m -> Some m.result_completion_id
    | SleepCommand m -> Some m.result_completion_id
    | RunCommand m -> Some m.result_completion_id
    | SleepCompletionNotification m -> Some m.completion_id
    | RunCompletionNotification m -> Some m.completion_id
    | _ -> None
  ;;

  let get_history_for_id q id =
    Queue.filter q ~f:(fun msg ->
      match message_id msg with
      | Some i when i = id -> true
      | _ -> false)
  ;;

  let get_non_directed_history q =
    Queue.filter q ~f:(fun msg -> Option.is_none (message_id msg))
  ;;
end

(* Which steps and timers the cancellation of an invocation reaches: those waited for
   when it comes, or else the next one. A replay has to reach the same ones, whatever the
   order in which the handler asks for them again, so for a cancellation that is in the
   history this is read from the order of the journal. *)
module Cancellation = struct
  type t =
    { mutable next : int (* identifiers count up from 0 *)
    ; waiting : (Error.t -> unit) Int.Table.t
    ; mutable reached : Int.Set.t option (* None until cancelled *)
    }

  let is_cancel = function
    | Msg.SignalNotification { signal_id = `Idx 1; _ } -> true
    | _ -> false
  ;;

  (* Commands are in the order of their identifiers. *)
  let reached_in_history history =
    let journal = Queue.to_list history in
    match List.split_while journal ~f:(Fn.non is_cancel) with
    | _, [] -> None
    | before, _cancel :: _ ->
      let ids f = Int.Set.of_list (List.filter_map before ~f) in
      let commands =
        ids (function
          | Msg.SleepCommand { result_completion_id = id; _ }
          | RunCommand { result_completion_id = id; _ } -> Some id
          | _ -> None)
      in
      let completed =
        ids (function
          | Msg.SleepCompletionNotification { completion_id = id; _ }
          | RunCompletionNotification { completion_id = id; _ } -> Some id
          | _ -> None)
      in
      let waiting = Set.diff commands completed in
      if not (Set.is_empty waiting)
      then Some waiting
      else (
        let next = Option.value_map (Set.max_elt commands) ~default:0 ~f:succ in
        Some (Int.Set.singleton next))
  ;;

  let create history =
    { next = 0
    ; waiting = Int.Table.create ()
    ; reached = reached_in_history history
    }
  ;;

  let is_cancelled t = Option.is_some t.reached
  let error = Error.of_exn Service.Cancelled

  (* The next step or timer, that [fail] ends. False if the cancellation has. *)
  let add t id ~fail =
    t.next <- id + 1;
    match t.reached with
    | Some reached when Set.mem reached id ->
      fail error;
      false
    | Some _ -> true
    | None ->
      Hashtbl.set t.waiting ~key:id ~data:fail;
      true
  ;;

  let completed t id = Hashtbl.remove t.waiting id

  (* Only the first one counts, as in a replay. *)
  let cancel t =
    if not (is_cancelled t)
    then (
      let waiting = t.waiting in
      let reached =
        if Hashtbl.is_empty waiting
        then Int.Set.singleton t.next
        else Int.Set.of_list (Hashtbl.keys waiting)
      in
      t.reached <- Some reached;
      Hashtbl.iter waiting ~f:(fun fail -> fail error);
      Hashtbl.clear waiting)
  ;;
end

module SysCallCtx = struct
  type t =
    { r : Msg.t Pipe.Reader.t (* read from SDK *)
    ; w : Msg.t Pipe.Writer.t (* write to SDK *)
    ; to_handler : Msg.t Pipe.Writer.t (* SDK uses this to write to me. *)
    }
  [@@deriving fields]

  (* [w] is externally provided by the SDK because all handlers write
     in the same pipe. *)
  let create w history =
    let r, to_handler = Pipe.create () in
    Pipe.transfer_in_without_pushback to_handler ~from:history;
    { r; w; to_handler }
  ;;

  (* For handlers starting an interaction with runtime through
     SDK. Either there is history and the first message of the
     interaction is received, either the provided message is sent if
     there is no previous history. Then interaction can continue. *)
  let send_or_receive_msg { r; w; _ } f =
    match Pipe.read_now r with
    | `Eof -> assert false
    | `Ok msg ->
      Lo.debug (fun m -> m "send_or_receive: got %a" Msg.pp msg);
      return msg
    | `Nothing_available ->
      Lo.debug (fun m -> m "send_or_receive: nothing available");
      (* [w] is closed if the handler ended without this step, once cancelled. *)
      f () >>= fun msg -> Pipe.write_if_open w msg >>| fun () -> msg
  ;;
end

(*
   SleepCommand -> SleepCompletionNotification
*)
let on_sleep ?name duration sctx result_completion_id iv =
  (* Process phase: send sleep msg to restate. *)
  let mk_msg () =
    let wake_up_time (* ms *) =
      let open Time_ns in
      add (now ()) duration |> to_int_ns_since_epoch |> fun x -> x / 1_000_000
    in
    Protocol.SleepCommandMessage.make ?name ~wake_up_time ~result_completion_id ()
    |> Msg.sleepcommand
    |> return
  in
  Lo.debug (fun m -> m "on_sleep");
  SysCallCtx.send_or_receive_msg sctx mk_msg
  >>= fun _sleepcmd ->
  (* Now I just need to wait for the completion notification. *)
  Pipe.iter_without_pushback sctx.r ~f:(function
    | Msg.SleepCompletionNotification _msg ->
      (* Replay phase: get sleep message from log. v must be a SleepMessage. *)
      Lo.debug (fun m -> m "got SleepCompletion notif");
      Ivar.fill_if_empty iv (Ok ())
    | _ -> assert false)
;;

(* Need an incremental counter? Run blocks need to be run in a
   deterministic order. I guess it is just for verification purposes? *)
let on_run (Service.Block.Block { name; enc; f; iv }) ctx sctx result_completion_id =
  let run_handler () =
    (* execute block *)
    Deferred.Result.map ~f:(Service.IO.construct enc) (f ctx)
    >>| (function
     | Ok v ->
       Protocol.ProposeRunCompletionMessage.make
         ~result_completion_id
         ~result:(`Value (Bytes.of_string v))
         ()
     | Error { code; message; _ } ->
       let v = Protocol.Failure.make ~code ~message () in
       Protocol.ProposeRunCompletionMessage.make
         ~result_completion_id
         ~result:(`Failure v)
         ())
    >>| Msg.proposeruncompletion
  in
  let mk_msg () =
    Protocol.RunCommandMessage.make ?name ~result_completion_id ()
    |> Msg.runcommand
    |> return
  in
  SysCallCtx.send_or_receive_msg sctx mk_msg
  >>= fun _run_msg ->
  (* loop till it works? *)
  let rec loop () =
    SysCallCtx.send_or_receive_msg sctx run_handler
    >>= function
    | Msg.RunCompletionNotification { result = `Failure _; _ } ->
      (* Got result from history, fill ivar.  *)
      loop ()
    | Msg.RunCompletionNotification { result = `Value v; _ } ->
      (* Got result from history, fill ivar.  *)
      return (Service.IO.destruct enc (Bytes.to_string v))
    | Msg.ProposeRunCompletion _ ->
      (* Proposed result, now wait for completion notification, and re-run? *)
      Pipe.values_available sctx.r >>= fun _ -> loop ()
    | _ -> assert false
  in
  (* Can only return Ok or terminal error because it is retried. TODO:
     Retry only N times? *)
  Monitor.try_with_or_error loop
  >>| function
  | Error _ as err -> Ivar.fill_if_empty iv err
  | Ok v -> Ivar.fill_if_empty iv (Ok (Ok v))
;;

let run_handler monitor f ctx input output r w history =
  (* Launch the handler. It can run for a long time. In parallel we
       need to process syscalls. *)
  let client_in, client_out = Pipe.create () in
  (* Here, messages need to be DISPATCHED. Use dynarrays of Mvars. *)
  let syscalls = Dynarray.create () in
  let res = Ivar.create () in
  let cancellation = Cancellation.create history in
  let fail iv err = Ivar.fill_if_empty iv (Error err) in
  let process_syscall = function
    | Service.Syscall.Sleep { duration; iv; name } ->
      Lo.debug (fun m -> m "sleep received");
      let id = Dynarray.length syscalls in
      let history = Msg.get_history_for_id history id in
      let sdk = SysCallCtx.create w history in
      Dynarray.add_last syscalls sdk;
      if Cancellation.add cancellation id ~fail:(fail iv)
      then don't_wait_for (on_sleep ?name duration sdk id iv);
      Deferred.unit
    | Run (Service.Block.Block { iv; _ } as block) ->
      let id = Dynarray.length syscalls in
      (* HERE, important, put all historical messages into handler's
         queue *)
      let ctx = Service.RunContext.create () in
      let history = Msg.get_history_for_id history id in
      let sdk = SysCallCtx.create w history in
      Dynarray.add_last syscalls sdk;
      if Cancellation.add cancellation id ~fail:(fail iv)
      then don't_wait_for (on_run block ctx sdk id);
      Deferred.unit
  in
  don't_wait_for (Pipe.iter client_in ~f:process_syscall);
  (* r contains messages past history. *)
  let on_runtime_msg x =
    Lo.debug (fun m -> m "<- %a" Msg.pp x);
    match x with
    | InputCommand inMsg ->
      let inputStr = Option.value_map inMsg.value ~default:"" ~f:Bytes.to_string in
      let input = Service.IO.destruct input inputStr in
      let ctx = Service.Context.create client_out ctx in
      don't_wait_for
        (Monitor.try_with (fun () -> f ctx input) >>| fun v -> Ivar.fill_exn res v);
      Deferred.unit
    (* Route commands. *)
    | RunCommand msg as x ->
      (* Send to mvar at result_completion_id. *)
      let sctx = Dynarray.get syscalls msg.result_completion_id in
      Pipe.write sctx.to_handler x
    | RunCompletionNotification msg as x ->
      let sctx = Dynarray.get syscalls msg.completion_id in
      Cancellation.completed cancellation msg.completion_id;
      (* Nobody reads it if the step was cancelled. *)
      Pipe.write_without_pushback sctx.to_handler x;
      Deferred.unit
    | SleepCommand msg as x ->
      let sctx = Dynarray.get syscalls msg.result_completion_id in
      Pipe.write sctx.to_handler x
    | SleepCompletionNotification msg as x ->
      let sctx = Dynarray.get syscalls msg.completion_id in
      Cancellation.completed cancellation msg.completion_id;
      Pipe.write_without_pushback sctx.to_handler x;
      Deferred.unit
    | SignalNotification _ as x ->
      (* Handlers cannot wait for the other signals. *)
      if Cancellation.is_cancel x then Cancellation.cancel cancellation;
      Deferred.unit
    | _ ->
      Lo.err (fun m -> m "unhandled case!");
      assert false
  in
  let to_append = Msg.get_non_directed_history history in
  let r = Pipe.concat [ Pipe.of_queue to_append; r ] in
  don't_wait_for
    (within' ~monitor (fun () ->
       Pipe.iter r ~f:on_runtime_msg >>= fun _end_st -> Deferred.unit));
  (* Wait for handler result and end the interaction with runtime. *)
  let fail_invocation failure =
    let msg = Protocol.OutputCommandMessage.(make ~result:(`Failure failure) ()) in
    Pipe.write_if_open w (Msg.outputcommand msg)
    >>= fun () -> Pipe.write_if_open w (Msg.end_ ())
  in
  let last_messages =
    Ivar.read res
    >>= function
    | (Error _ | Ok (Error _)) as result
      when Cancellation.is_cancelled cancellation
           && not
                (match result with
                 | Ok (Error failure) -> Service.is_terminal_failure failure
                 | _ -> false) ->
      (* Retrying it would undo the cancellation. *)
      fail_invocation (Protocol.Failure.make ~code:409 ~message:"cancelled" ())
    | Error exn ->
      (* terminal error *)
      let message = Exn.to_string exn in
      fail_invocation (Protocol.Failure.make ~code:500 ~message ())
    | Ok (Error failure) when Service.is_terminal_failure failure ->
      (* A client error: the request is wrong and stays wrong. Ending the
         invocation with it, as the handlers that return one document, instead of
         a retry that never ends. *)
      fail_invocation failure
    | Ok (Error { Protocol.Failure.code; message }) ->
      (* non terminal: the runtime retries *)
      let msg = Protocol.ErrorMessage.make ~code ~message () in
      Pipe.write_if_open w (Msg.error msg)
    | Ok (Ok res) ->
      let oStr = Service.IO.construct output res in
      (* headers contains some potentially useful stuff. *)
      (* Call [name] with [value] if present. *)
      (* And eventually return OutputCmd and End. *)
      let msg =
        Protocol.OutputCommandMessage.(make ~result:(`Value (Bytes.of_string oStr)) ())
      in
      Pipe.write_if_open w (Msg.outputcommand msg)
      >>= fun () -> Pipe.write_if_open w (Msg.end_ ())
  in
  (* Nothing follows End or an error: closing the pipe ends the response
     stream (send_out_messages). Left open, the runtime waits out its
     draining timeout (about 10s) before completing the invocation. *)
  last_messages >>| fun () -> Pipe.close w
;;

let send_out_messages r =
  let now =
    let t = Ptime_clock.now () in
    let date, (time, _tz) = Ptime.to_date_time t in
    `IMF (Ptime.weekday t, date, time)
  in
  let headers =
      [ "content-type", "application/vnd.restate.invocation.v5"
      ; "x-restate-server", "restate-sdk-ocaml/v0.0.0" (* TODO: dynamic *)
      ; "date", Http_date.encode now
      ]
  in
  let next () =
    Pipe.read' r
    >>| function
    | `Eof ->
      (* The invocation is over: end the stream so the runtime completes it
         at once. *)
      None
    | `Ok msgs ->
      let b = Buffer.create 256 in
      Queue.iter msgs ~f:(fun msg ->
        Lo.debug (fun m -> m "-> %a" Msg.pp msg);
        Msg.add_to b msg);
      Some (Buffer.contents b)
  in
  (* When the runtime leaves, nobody reads [r] anymore and the handler waits on its next
     message forever. Closing [r] would fail the step instead, and the handler would go on
     to deal with an error that never happened. *)
  Httpd_async.response ~headers 200 (Httpd_async.stream next)
;;

module Parser = struct
  type t =
    | Before of (read_write, Iobuf.seek) Iobuf.t
    | After of
        { code : int
        ; flags : int
        ; buf : (read_write, Iobuf.seek) Iobuf.t
        }

  let create () = Before (Iobuf.create ~len:8)

  let fill t src =
    let q = Queue.create () in
    let rec loop t =
      match t with
      | Before buf ->
        (* try to fill buf completely *)
        let _nb_read = Iobuf.Blit_consume_and_fill.blit_maximal ~src ~dst:buf in
        if Iobuf.length buf > 0
        then
          (* unable to read full header, returning *)
          t
        else (
          (* read full header *)
          Iobuf.flip_lo buf;
          let hdr = Iobuf.Consume.int64_t_be buf in
          let part1 = Int64.(hdr lsr 32 |> to_int_exn) in
          let code = part1 lsr 16 in
          let flags = part1 land 0xffff in
          let len = Int64.(hdr land 0xff_ff_ff_ffL |> to_int_exn) in
          (* Lo.debug (fun m -> m "read %d bytes from iobuf" len); *)
          let buf = Iobuf.create ~len in
          loop (After { code; flags; buf }))
      | After { buf; code; _ } ->
        (* read a maximum of bytes *)
        let _copied = Iobuf.Blit_consume_and_fill.blit_maximal ~src ~dst:buf in
        if Iobuf.length buf > 0
        then t (* cannot read a full message. *)
        else
          (* read full message *)
          let open Ocaml_protoc_plugin in
          Iobuf.flip_lo buf;
          let rd = Reader.create (Iobuf.to_string buf) in
          let resp = Msg.of_proto code rd in
          Queue.enqueue q resp;
          loop (create ())
    in
    loop t, q
  ;;
end

let on_invoke (req : Httpd_async.request) svcs svc hdl =
  (* TODO: An arbitrary path MAY prepend the aforementioned path format. *)
  (* Find the handler named hdl from svc named svc. *)
  match Map.find svcs svc with
  | None ->
    (* TODO: tell server we don’t have it. *)
    assert false
  | Some (Service.S { ty; ctx; _ }) ->
    (* check if we have handler. *)
    let handler_r, sdk_w = Pipe.create () in
    let sdk_r, handler_w = Pipe.create () in
    let monitor = Monitor.create () in
    don't_wait_for
      (within' ~monitor (fun () ->
         (* Accumulate history messages. It is apparently not possible
            to know when history obtained is complete. *)
         Pipe.read handler_r
         >>= (function
          | `Ok (Msg.Start { known_entries; _ }) -> return known_entries
          | _ -> assert false)
         >>= fun num_values ->
         Lo.debug (fun m -> m "Backlog has %d entries" num_values);
         Pipe.read_exactly ~num_values handler_r
         >>= (function
          | `Exactly history -> return history
          | _ -> assert false)
         >>= fun history ->
         Lo.debug (fun m ->
           m "Read %d initial messages from runtime" (Queue.length history));
         match ty with
         | Service hs ->
           (match Map.find hs hdl with
            | None -> assert false
            | Some (H hdl) ->
              run_handler
                monitor
                hdl.f
                ctx
                hdl.input
                hdl.output
                handler_r
                handler_w
                history)
         | Object { shared; exclusive } ->
           (match Map.find shared hdl with
            | None ->
              (match Map.find exclusive hdl with
               | None -> assert false
               | Some (H hdl) ->
                 run_handler
                   monitor
                   hdl.f
                   ctx
                   hdl.input
                   hdl.output
                   handler_r
                   handler_w
                   history)
            | Some (H hdl) ->
              run_handler
                monitor
                hdl.f
                ctx
                hdl.input
                hdl.output
                handler_r
                handler_w
                history)
         | Workflow _ -> assert false));
    Lo.debug (fun m -> m "invoke");
    Monitor.detach_and_iter_errors monitor ~f:(fun exn ->
      Lo.err (fun m -> m "got exn from monitor: %a" Exn.pp exn);
      (* Guess we need to close the interaction with an error here. *)
      let message = Exn.to_string exn in
      let err = Protocol.ErrorMessage.make ~message () in
      (* The pipe is closed once the invocation has ended. *)
      Pipe.write_without_pushback_if_open handler_w (Msg.error err));
    (* The runtime keeps its side open while the invocation runs. *)
    let rec receive p =
      Httpd_async.Body.next req.body
      >>= function
      | Ok (Some data) ->
        let p, msgs = Parser.fill p (Iobuf.of_string data) in
        Pipe.transfer_in_without_pushback sdk_w ~from:msgs;
        receive p
      | Ok None ->
        Lo.debug (fun m -> m "the runtime has sent everything");
        Deferred.unit
      | Error err ->
        Lo.debug (fun m -> m "request: %s" (Httpd.Server.error_to_string err));
        Deferred.unit
    in
    don't_wait_for (within' ~monitor (fun () -> receive (Parser.create ())));
    send_out_messages sdk_r
;;

let handler svcs (req : Httpd_async.request) =
  Lo.debug (fun m ->
    m "got request %s %s" (Navette_kit.Method.to_string req.meth) req.target);
  let target = String.split req.target ~on:'/' in
  (* TODO: check header content-type and check that we support the
     protocol version.

     The SDK MUST return back the same content-type in the successful
     response case. If the SDK doesn't support the content-type, It
     SHOULD close the stream replying back with a 415 status code. *)
  match req.meth, List.tl_exn target with
  | `GET, [ "discover" ] ->
    (* Endpoint used by server to discover what SDK exposes. *)
    let svcs =
      Map.fold svcs ~init:[] ~f:(fun ~key:_ ~data a -> Service.description data :: a)
    in
    return (handle_discover req svcs)
  | `POST, "invoke" :: svc :: hdl :: _ -> return (on_invoke req svcs svc hdl)
  | _, _target ->
    Lo.err (fun m -> m "unknown target %s" req.target);
    return (Httpd_async.response 404 Empty)
;;

(* An invocation may stay quiet for as long as its longest step or timer. *)
let config =
  { Httpd.Server.default_config with read_timeout = Float.infinity }
;;

let create_server port svcs =
  Lo.debug (fun m -> m "Starting server at port %d" port);
  let on_error _req exn _backtrace =
    Lo.err (fun m -> m "handler error %a" Exn.pp exn)
  in
  let server = Httpd_async.create ~config ~on_error (handler svcs) in
  Tcp.Server.create_sock
    ~on_handler_error:
      (`Call (fun _ exn -> Lo.err (fun m -> m "connection error %a" Exn.pp exn)))
    (Tcp.Where_to_listen.of_port port)
    (fun _addr sock -> Httpd_async.serve server (Socket.fd sock))
;;

(* Type of a Restate SDK. It has N services indexed by name, each of
   them can have M handlers indexed by name. There are constraints
   depending of the type of the service. *)
type t =
  { srv : (Socket.Address.Inet.t, int) Tcp.Server.t
  ; svcs : Service.t String.Map.t
  }
[@@deriving fields]

let create ~port svcs =
  let svcs =
    List.fold_left svcs ~init:String.Map.empty ~f:(fun a (Service.S { name; _ } as x) ->
      Map.set a ~key:name ~data:x)
  in
  create_server port svcs >>| fun srv -> Fields.create ~srv ~svcs
;;

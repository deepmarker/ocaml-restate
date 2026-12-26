open Core

(* Which failures a handler returns end the invocation and which are retried. *)
let () =
  let failure code = Restate.Service.Protocol.Failure.make ~code ~message:"x" () in
  List.iter [ 400; 404; 409; 422; 499 ] ~f:(fun c ->
    assert (Restate.Service.is_terminal_failure (failure c)));
  List.iter [ 408; 429; 500; 502; 503; 399; 200 ] ~f:(fun c ->
    assert (not (Restate.Service.is_terminal_failure (failure c))))
;;

(* Protobuf's JSON, to text and back. *)
let io =
  Restate.Service.IO.pb_json
    (fun _ json -> json)
    (fun json -> Ok json)
;;

let () =
  let open Restate.Service.IO in
  let json =
    `Assoc
      [ "a", `Int (-3)
      ; "b", `Float 1.5
      ; "c", `List [ `Null; `Bool true ]
      ; "d", `String "9223372036854775807 \"\n"
      ; "e", `Int (1 lsl 32)
      ]
  in
  let text = construct io json in
  [%test_result: string]
    text
    ~expect:
      {|{"a":-3,"b":1.5,"c":[null,true],"d":"9223372036854775807 \"\n","e":4294967296}|};
  assert (Poly.equal (destruct io text) json);
  [%test_result: string] (construct io (`Int Int.max_value)) ~expect:{|"4611686018427387903"|};
  (* What a double cannot hold is refused, not rounded. *)
  List.iter [ "9007199254740993"; "{"; "" ] ~f:(fun text ->
    assert (Result.is_error (Result.try_with (fun () -> destruct io text))))
;;

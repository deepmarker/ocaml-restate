# ocaml-restate

[Restate](https://restate.dev) for OCaml, on [Async](https://github.com/janestreet/async):

- `Restate.Service` and `Restate.SDK`: write services and virtual objects, and serve them to Restate over HTTP/2.
- `Restate.Client`: call handlers through Restate's ingress.

Payloads are JSON, described with [jsont](https://erratique.ch/software/jsont), or protobuf (binary or its JSON mapping), with the modules that [ocaml-protoc-plugin](https://github.com/andersfugmann/ocaml-protoc-plugin) generates.

## Example

```ocaml
open Core
open Async
open Restate
open Service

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

let service = create ~name:"Example" ~doc:"" ~handlers:[ Handler.pack succ ] ~ctx:()
let serve () = SDK.create ~port:9998 [ service ]
let call x = Client.invoke (Uri.of_string "http://localhost:8080/Example") succ x
```

[example/main.ml](example/main.ml) is a complete program. With a `restate-server` running:

```sh
dune exec example/main.exe -- serve &
curl localhost:9070/deployments --json '{"uri": "http://localhost:9998"}'
dune exec example/main.exe -- call 41
```

## Failures

A failure that a handler returns with a 4xx code, other than 408 and 429, ends the invocation, and so does an exception. Restate retries the others.

## Cancellation

Cancelling an invocation raises `Service.Cancelled` from the `run` or `sleep` it waits for, or else from the next one. Those after run as usual, so a handler can undo what it did. A handler without any runs to its end. A cancelled invocation is never retried: if its handler fails, it ends with failure 409, "cancelled". See [service.mli](lib/service.mli).

## What is missing

This covers version 5 of the [service protocol](https://github.com/restatedev/service-protocol), and of it only `run` and `sleep`. Workflows can be described but not run yet, and there is no state, no awakeables, no signals but cancellation, no calls from one handler to another, and no verification of request identity.

## Installing

[navette](https://github.com/ocaml-sdks/navette), the HTTP client and server, is not in opam yet:

```sh
opam pin add -n https://github.com/ocaml-sdks/navette.git
opam pin add https://github.com/deepmarker/ocaml-restate.git
```

## License

MIT. `lib/protocol.proto` and `lib/discovery.proto` come from Restate's service protocol, also MIT: see [lib/LICENSE.service-protocol](lib/LICENSE.service-protocol).

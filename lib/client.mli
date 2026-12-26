open Async

(** [invoke url handler input] calls [handler] through Restate's ingress and waits for
    its result, however long it takes. [url] is the ingress' address followed by the name
    of the service: [http://localhost:8080/Greeter].

    [key] names the virtual object or the workflow. Without it, a workflow or an
    exclusive handler gets a random one. Calls with the same [idempotency_key] run the
    handler once.

    A status that is not 2xx is an error, with what Restate answered. *)
val invoke
  :  ?idempotency_key:string
  -> ?key:string
  -> Uri.t
  -> (_, _, 'i, 'o, _) Service.Handler.handler
  -> 'i
  -> 'o Deferred.Or_error.t

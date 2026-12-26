open Async

type t

(** [create ~port svcs] returns an SDK bound on TCP [port] serving
    [svcs]. *)
val create : port:int -> Service.t list -> t Deferred.t

(** [srv t] is the underlying server. Close it when you're done. *)
val srv : t -> (Socket.Address.Inet.t, int) Tcp.Server.t

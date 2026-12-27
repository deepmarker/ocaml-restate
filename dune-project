(lang dune 3.17)

(name restate)

(generate_opam_files true)

(source
 (github deepmarker/ocaml-restate))

(authors "Vincent Bernardoff <vb@luminar.eu.org>")

(maintainers "Vincent Bernardoff <vb@luminar.eu.org>")

(license MIT)

(documentation https://github.com/deepmarker/ocaml-restate)

(package
 (name restate)
 (synopsis "Restate SDK and client for Async")
 (description
  "Write Restate (https://restate.dev) services and virtual objects as Async functions, with durable steps and timers, and call handlers through Restate's ingress. Payloads are JSON (jsont) or protobuf (ocaml-protoc-plugin).")
 (depends
  (ocaml
   (>= 5.2))
  core
  core_unix
  async
  ppx_jane
  jsont
  bytesrw
  (ocaml-protoc-plugin
   (>= 6.2.0))
  logs
  (http-date
   (>= 0.2))
  ptime
  uri
  navette-httpc
  navette-httpd
  navette-kit
  navette-async))

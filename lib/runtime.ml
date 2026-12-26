(* The names this library uses for ocaml-protoc-plugin's modules. *)

module Reader = Ocaml_protoc_plugin.Reader
module Json = Ocaml_protoc_plugin.Json

module PResult = struct
  include Ocaml_protoc_plugin.Result

  let ok_exn r = get ~msg:"protobuf deserialization failed" r
end

module Writer = struct
  include Ocaml_protoc_plugin.Writer

  module To_bytes = struct
    let contents = contents
  end
end

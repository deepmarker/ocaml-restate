open Core

(* An object, as a list of its members in document order. *)
let assoc (type a) (value : a Jsont.t) : (string * a) list Jsont.t =
  let enc =
    { Jsont.Object.Mems.enc =
        (fun f l acc ->
          List.fold l ~init:acc ~f:(fun acc (k, v) -> f Jsont.Meta.none k v acc))
    }
  in
  let mems =
    Jsont.Object.Mems.map
      ~dec_empty:(fun () -> [])
      ~dec_add:(fun _ k v acc -> (k, v) :: acc)
      ~dec_finish:(fun _ acc -> List.rev acc)
      ~enc
      value
  in
  Jsont.Object.(
    map ~kind:"members" (fun l -> l) |> keep_unknown mems ~enc:Fun.id |> finish)
;;

module Handler = struct
  module Input = struct
    type t =
      { content_type : string
      ; required : bool
      ; schema : Jsont.json option
      }
    [@@deriving fields]

    let jsont =
      Jsont.Object.(
        map ~kind:"input" (fun content_type required schema ->
          { content_type; required; schema })
        |> mem "contentType" Jsont.string ~enc:(fun t -> t.content_type)
        |> mem "required" Jsont.bool ~enc:(fun t -> t.required)
        |> opt_mem "jsonSchema" Jsont.json ~enc:(fun t -> t.schema)
        |> finish)
    ;;
  end

  module Output = struct
    type t =
      { content_type : string
      ; set_content_type_if_empty : bool
      ; schema : Jsont.json option
      }
    [@@deriving fields]

    let jsont =
      Jsont.Object.(
        map ~kind:"output" (fun content_type set_content_type_if_empty schema ->
          { content_type; set_content_type_if_empty; schema })
        |> mem "contentType" Jsont.string ~enc:(fun t -> t.content_type)
        |> mem "setContentTypeIfEmpty" Jsont.bool ~enc:(fun t -> t.set_content_type_if_empty)
        |> opt_mem "jsonSchema" Jsont.json ~enc:(fun t -> t.schema)
        |> finish)
    ;;
  end

  type _ typ =
    | Workflow : [ `Workflow ] typ
    | Exclusive : [ `Exclusive ] typ
    | Shared : [ `Shared ] typ
  [@@deriving variants]

  type ty = P : _ typ -> ty

  type t =
    { name : string
    ; doc : string
    ; meta : (string, string) List.Assoc.t
    ; ty : ty
    ; input : Input.t
    ; output : Output.t
    }
  [@@deriving fields]

  let typ =
    Jsont.enum [ "WORKFLOW", P Workflow; "EXCLUSIVE", P Exclusive; "SHARED", P Shared ]
  ;;

  let jsont =
    Jsont.Object.(
      map ~kind:"handler" (fun name doc meta ty input output ->
        { name; doc; meta; ty; input; output })
      |> mem "name" Jsont.string ~enc:(fun t -> t.name)
      |> mem "documentation" Jsont.string ~enc:(fun t -> t.doc)
      |> mem "metadata" (assoc Jsont.string) ~enc:(fun t -> t.meta)
      |> mem "ty" typ ~enc:(fun t -> t.ty)
      |> mem "input" Input.jsont ~enc:(fun t -> t.input)
      |> mem "output" Output.jsont ~enc:(fun t -> t.output)
      |> finish)
  ;;
end

module Service = struct
  type typ =
    | Service
    | VirtualObject
    | Workflow
  [@@deriving variants]

  let typ =
    Jsont.enum [ "SERVICE", Service; "VIRTUAL_OBJECT", VirtualObject; "WORKFLOW", Workflow ]
  ;;

  type t =
    { name : string
    ; doc : string
    ; ty : typ
    ; handlers : Handler.t list
    }
  [@@deriving fields]

  let jsont =
    Jsont.Object.(
      map ~kind:"service" (fun name doc ty handlers -> { name; doc; ty; handlers })
      |> mem "name" Jsont.string ~enc:(fun t -> t.name)
      |> mem "documentation" Jsont.string ~enc:(fun t -> t.doc)
      |> mem "ty" typ ~enc:(fun t -> t.ty)
      |> mem "handlers" (Jsont.list Handler.jsont) ~enc:(fun t -> t.handlers)
      |> finish)
  ;;
end

type t =
  { min_version : int
  ; max_version : int
  ; mode : mode
  ; services : Service.t list
  }

and mode =
  | BidiStream
  | RequestResponse

let mode = Jsont.enum [ "BIDI_STREAM", BidiStream; "REQUEST_RESPONSE", RequestResponse ]

let create ?(min_version = 5) ?(max_version = 5) ?(mode = BidiStream) services =
  { min_version; max_version; mode; services }
;;

let jsont =
  Jsont.Object.(
    map ~kind:"endpoint manifest" (fun min_version max_version mode services ->
      { min_version; max_version; mode; services })
    |> mem "minProtocolVersion" Jsont.int ~enc:(fun t -> t.min_version)
    |> mem "maxProtocolVersion" Jsont.int ~enc:(fun t -> t.max_version)
    |> mem "protocolMode" mode ~enc:(fun t -> t.mode)
    |> mem "services" (Jsont.list Service.jsont) ~enc:(fun t -> t.services)
    |> finish)
;;

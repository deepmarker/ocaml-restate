open Core

(* The integers that a JSON number, a double, holds exactly. *)
let max_exact = 1 lsl 53

let rec to_jsont : Runtime.Json.t -> Jsont.json = function
  | `Null -> Jsont.Json.null ()
  | `Bool b -> Jsont.Json.bool b
  | `Int i when Int.abs i <= max_exact -> Jsont.Json.number (Float.of_int i)
  | `Int i -> Jsont.Json.string (Int.to_string i)
  | `Float f -> Jsont.Json.number f
  | `String s -> Jsont.Json.string s
  | `List items -> Jsont.Json.list (List.map items ~f:to_jsont)
  | `Assoc members ->
    Jsont.Json.object'
      (List.map members ~f:(fun (name, value) -> Jsont.Json.name name, to_jsont value))
;;

let of_number f =
  if not (Float.is_integer f)
  then `Float f
  else if Float.(abs f < of_int max_exact)
  then `Int (Int.of_float f)
  else failwithf "the number %.17g may have been rounded: write it as a string" f ()
;;

let rec of_jsont : Jsont.json -> Runtime.Json.t = function
  | Null _ -> `Null
  | Bool (b, _) -> `Bool b
  | Number (f, _) -> of_number f
  | String (s, _) -> `String s
  | Array (items, _) -> `List (List.map items ~f:of_jsont)
  | Object (members, _) ->
    `Assoc (List.map members ~f:(fun ((name, _), value) -> name, of_jsont value))
;;

let to_string t =
  Result.ok_or_failwith (Jsont_bytesrw.encode_string Jsont.json (to_jsont t))
;;

let of_string text =
  of_jsont (Result.ok_or_failwith (Jsont_bytesrw.decode_string Jsont.json text))
;;

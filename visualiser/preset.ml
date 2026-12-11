type t = (string, string) Hashtbl.t
type error = Shaders | Too_long

let error_to_string = function
  | Shaders -> "it needs a graphics processor"
  | Too_long -> "it is too long"

(* Ten times the longest there is. *)
let longest = 512 * 1024

let of_string text =
  if String.length text > longest then Error Too_long
  else
    let t = Hashtbl.create 256 in
    List.iter
      (fun line ->
        match String.index_opt line '=' with
        | None -> ()
        | Some at ->
            let name =
              String.lowercase_ascii (String.trim (String.sub line 0 at))
            in
            let value =
              String.sub line (at + 1) (String.length line - at - 1)
            in
            if not (Hashtbl.mem t name) then
              Hashtbl.add t name (String.trim value))
      (String.split_on_char '\n' text);
    if Hashtbl.mem t "warp_1" || Hashtbl.mem t "comp_1" then Error Shaders
    else Ok t

(* The number a text starts with, whatever follows it. *)
let leading text =
  let length = String.length text in
  let rec stop i =
    if
      i < length
      && match text.[i] with '0' .. '9' | '.' | '-' | '+' -> true | _ -> false
    then stop (i + 1)
    else i
  in
  float_of_string_opt (String.sub text 0 (stop 0))

let number t name ~default =
  match Hashtbl.find_opt t (String.lowercase_ascii name) with
  | None -> default
  | Some text -> Option.value (leading text) ~default

let flag t name ~default =
  let default = if default then 1. else 0. in
  not (Float.equal (number t name ~default) 0.)

let without_comment line =
  let length = String.length line in
  let rec from i =
    if i + 1 >= length then line
    else if
      (line.[i] = '/' && line.[i + 1] = '/')
      || (line.[i] = '\\' && line.[i + 1] = '\\')
    then String.sub line 0 i
    else from (i + 1)
  in
  from 0

let code t name =
  let b = Buffer.create 1024 in
  let rec line n =
    match Hashtbl.find_opt t (name ^ Int.to_string n) with
    | None -> Buffer.contents b
    | Some text ->
        let text =
          if String.starts_with ~prefix:"`" text then
            String.sub text 1 (String.length text - 1)
          else text
        in
        Buffer.add_string b (without_comment text);
        line (n + 1)
  in
  line 1

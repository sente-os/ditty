type file = { path : string; name : string; id : string }
type error = [ `Skin_folder of string ]

let error_to_string : error -> string = function
  | `Skin_folder why -> "The skin could not be kept: " ^ why

let is_skin name =
  String.equal (String.lowercase_ascii (Filename.extension name)) ".wsz"

(* A name from a URL may be as the URL held it. *)
let unescaped name =
  let b = Buffer.create (String.length name) in
  let rec from at =
    if at < String.length name then
      let code =
        if name.[at] = '%' && at + 2 < String.length name then
          int_of_string_opt ("0x" ^ String.sub name (at + 1) 2)
        else None
      in
      match code with
      | Some code when code >= 32 ->
          Buffer.add_char b (Char.chr (code land 0xff));
          from (at + 3)
      | Some _ | None ->
          Buffer.add_char b name.[at];
          from (at + 1)
  in
  from 0;
  let text = Buffer.contents b in
  if String.is_valid_utf_8 text then text else name

let file folder name =
  let path = Filename.concat folder name in
  match Digest.file path with
  | exception Sys_error _ -> None
  | digest ->
      Some
        {
          path;
          name = unescaped (Filename.remove_extension name);
          id = Digest.to_hex digest;
        }

let files folder =
  match Sys.readdir folder with
  | exception Sys_error _ -> []
  | names ->
      List.filter is_skin (Array.to_list names)
      |> List.filter_map (file folder)
      |> List.sort (fun a b ->
          String.compare
            (String.lowercase_ascii a.name)
            (String.lowercase_ascii b.name))

(* Well under what a file's name may be, with an id and its ending after. *)
let longest = 160

let file_name name =
  let name =
    String.map
      (function
        | '/' | '\\' | ':' | '*' | '?' | '"' | '<' | '>' | '|'
        | '\000' .. '\031'
        | '\127' ->
            '_'
        | c -> c)
      (String.trim name)
  in
  let name =
    if String.starts_with ~prefix:"." name then
      "_" ^ String.sub name 1 (String.length name - 1)
    else name
  in
  let name =
    if String.length name <= longest then name
    else
      (* Not through a letter of several bytes. *)
      let rec stop at =
        if at > 0 && Char.code name.[at] land 0xc0 = 0x80 then stop (at - 1)
        else at
      in
      String.sub name 0 (stop longest)
  in
  if String.equal name "" then "Skin" else name

let keep ~folder ~name data =
  let id = Digest.to_hex (Digest.string data) in
  match List.find_opt (fun file -> String.equal file.id id) (files folder) with
  | Some file -> Ok file
  | None -> (
      let name = file_name (unescaped name) in
      let taken = Sys.file_exists (Filename.concat folder (name ^ ".wsz")) in
      let name = if taken then name ^ " " ^ String.sub id 0 8 else name in
      let path = Filename.concat folder (name ^ ".wsz") in
      match
        Out_channel.with_open_bin path (fun file ->
            output_string file data;
            flush file)
      with
      | () -> Ok { path; name = unescaped name; id }
      | exception Sys_error why -> Error (`Skin_folder why))

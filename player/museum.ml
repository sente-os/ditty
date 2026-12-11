type skin = { id : string; name : string }
type page = { skins : skin list; last : bool }
type error = [ `Museum of [ `Unreadable ] ]

let error_to_string : error -> string = function
  | `Museum `Unreadable -> "The museum answered what Ditty cannot read."

let page_size = 30

(* The fields in the order they are read in. *)
let fields = "{md5 filename nsfw}"

let page ~search from =
  let query =
    match String.trim search with
    | "" ->
        Printf.sprintf "{skins(sort:MUSEUM,first:%d,offset:%d){nodes%s}}"
          page_size from fields
    | words ->
        let words =
          String.map
            (function '"' | '\\' | '\000' .. '\031' -> ' ' | c -> c)
            words
        in
        Printf.sprintf
          {|{search_classic_skins(query:"%s",first:%d,offset:%d,nsfw:false)%s}|}
          words page_size from fields
  in
  "https://api.webamp.org/graphql?query=" ^ Cover.escaped query

let is_id text =
  String.length text = 32
  && String.for_all
       (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false)
       text

(* A JSON text from after its quotation mark, and where it ends. *)
let text json start =
  let b = Buffer.create 32 in
  let rec from at =
    if at >= String.length json then None
    else
      match json.[at] with
      | '"' -> Some (Buffer.contents b, at + 1)
      | '\\' -> escaped (at + 1)
      | c ->
          Buffer.add_char b c;
          from (at + 1)
  and escaped at =
    if at >= String.length json then None
    else
      match json.[at] with
      | 'u' ->
          if at + 4 >= String.length json then None
          else
            let code = int_of_string_opt ("0x" ^ String.sub json (at + 1) 4) in
            let char =
              match code with
              | Some code when Uchar.is_valid code -> Uchar.of_int code
              | Some _ | None -> Uchar.rep
            in
            Buffer.add_utf_8_uchar b char;
            from (at + 5)
      | 'b' | 'f' | 'n' | 'r' | 't' ->
          Buffer.add_char b ' ';
          from (at + 1)
      | c ->
          Buffer.add_char b c;
          from (at + 1)
  in
  from start

let follows json at part =
  at + String.length part <= String.length json
  && String.equal (String.sub json at (String.length part)) part

let name file =
  let ending = String.lowercase_ascii (Filename.extension file) in
  let name =
    if List.exists (String.equal ending) [ ".wsz"; ".zip" ] then
      Filename.remove_extension file
    else file
  in
  String.trim (String.map (function '_' -> ' ' | c -> c) name)

(* Each skin there is, or [None] for one left out. No name holds what one
   starts with: its quotation marks are escaped. *)
let skins json =
  let start = {|{"md5":"|} in
  let after at part =
    if follows json at part then Some (at + String.length part) else None
  in
  let ( let* ) = Option.bind in
  let skin at =
    let* id, at = text json at in
    let* at = after at {|,"filename":"|} in
    let* file, at = text json at in
    let* at = after at {|,"nsfw":|} in
    if is_id id && follows json at "false" then Some { id; name = name file }
    else None
  in
  let rec from at found =
    match Cover.find ~from:at start json with
    | None -> List.rev found
    | Some at ->
        let at = at + String.length start in
        from at (skin at :: found)
  in
  from 0 []

let page_of_string json =
  if Option.is_none (Cover.find {|"data":{|} json) then
    Error (`Museum `Unreadable)
  else
    let all = skins json in
    Ok
      { skins = List.filter_map Fun.id all; last = List.length all < page_size }

let files = "https://r2.webampskins.org/"
let picture { id; _ } = files ^ "screenshots/" ^ id ^ ".png"
let file { id; _ } = files ^ "skins/" ^ id ^ ".wsz"

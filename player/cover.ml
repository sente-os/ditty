let part data at length =
  if at < 0 || length < 0 || at > String.length data - length then None
  else Some (String.sub data at length)

let byte data at =
  if at < 0 || at >= String.length data then None
  else Some (Char.code data.[at])

let ( let* ) = Option.bind

(* Big-endian, [bits] of each byte. *)
let number ?(bits = 8) data at length =
  Option.map
    (String.fold_left (fun n c -> (n lsl bits) lor Char.code c) 0)
    (part data at length)

(* ID3's synchsafe. *)
let safe = number ~bits:7
let rest data at = part data at (String.length data - at)

(* Where [text] is in [data], from [from] on. *)
let find ?(from = 0) text data =
  let length = String.length text in
  let rec at i =
    if i > String.length data - length then None
    else if String.equal (String.sub data i length) text then Some i
    else at (i + 1)
  in
  at from

let picture data =
  let starts prefix = String.starts_with ~prefix data in
  if starts "\xff\xd8" || starts "\x89PNG" then Some data else None

(* More than a song's tags come to. *)
let largest = 32 * 1024 * 1024

let read_at file at length =
  if at < 0 || length < 0 || length > largest then None
  else (
    In_channel.seek file (Int64.of_int at);
    In_channel.really_input_string file length)

(* ID3 of versions 2.2 to 2.4. *)
module Id3 = struct
  (* A 0 after each 255 was put there so no player takes the two for sound. *)
  let restored data =
    let b = Buffer.create (String.length data) in
    String.iteri
      (fun i c ->
        if not (Char.equal c '\000' && i > 0 && Char.equal data.[i - 1] '\xff')
        then Buffer.add_char b c)
      data;
    Buffer.contents b

  (* Past a description, whose end is two bytes in UTF-16. *)
  let after_description data at ~wide =
    let rec ends at =
      if wide then
        let* two = part data at 2 in
        if String.equal two "\000\000" then Some (at + 2) else ends (at + 2)
      else Option.map succ (String.index_from_opt data at '\000')
    in
    if at > String.length data then None else ends at

  (* Whether it is the front cover, and it. *)
  let of_frame ~version data =
    let* encoding = byte data 0 in
    let wide = encoding = 1 || encoding = 2 in
    let* kind_at =
      if version = 2 then Some 4 else after_description data 1 ~wide:false
    in
    let* kind = byte data kind_at in
    let* at = after_description data (kind_at + 1) ~wide in
    let* data = Option.bind (rest data at) picture in
    Some (kind = 3, data)

  (* Its header's length, and the frame's name, data and whole length. *)
  let frame ~version data at =
    if version = 2 then
      let* name = part data at 3 in
      let* length = number data (at + 3) 3 in
      let* frame = part data (at + 6) length in
      Some (name, frame, 6 + length)
    else
      let* name = part data at 4 in
      let* length =
        if version = 4 then safe data (at + 4) 4 else number data (at + 4) 4
      in
      let* flags = byte data (at + 9) in
      let* frame = part data (at + 10) length in
      let frame =
        if version = 4 then
          let frame =
            if flags land 1 = 0 then frame
            else Option.value (rest frame 4) ~default:""
          in
          if flags land 2 = 0 then frame else restored frame
        else frame
      in
      Some (name, frame, 10 + length)

  let picture ~version data =
    let rec frames at found =
      match frame ~version data at with
      | None -> found
      | Some (name, frame_data, length) -> (
          match name with
          | "PIC" | "APIC" -> (
              match of_frame ~version frame_data with
              | Some (true, picture) -> Some picture
              | Some (false, picture) ->
                  frames (at + length)
                    (Some (Option.value found ~default:picture))
              | None -> frames (at + length) found)
          | _ ->
              if String.starts_with ~prefix:"\000" name then found
              else frames (at + length) found)
    in
    frames 0 None

  let length header = Option.map (fun n -> n + 10) (safe header 6 4)

  let read file header =
    let* version = byte header 3 in
    let* flags = byte header 5 in
    let* length = safe header 6 4 in
    let* data = read_at file 10 length in
    let data =
      if flags land 0x80 <> 0 && version < 4 then restored data else data
    in
    let* data =
      if flags land 0x40 = 0 || version = 2 then Some data
      else if version = 4 then
        Option.bind (safe data 0 4) (fun length -> rest data length)
      else Option.bind (number data 0 4) (fun length -> rest data (length + 4))
    in
    picture ~version data
end

module Flac = struct
  let of_block data =
    let* mime = number data 4 4 in
    let* described = number data (8 + mime) 4 in
    let at = 12 + mime + described + 16 in
    let* length = number data at 4 in
    Option.bind (part data (at + 4) length) picture

  let rec read file at =
    let* header = read_at file at 4 in
    let* kind = byte header 0 in
    let* length = number header 1 3 in
    let next () =
      if kind land 0x80 <> 0 then None else read file (at + 4 + length)
    in
    if kind land 0x7f <> 6 then next ()
    else
      match Option.bind (read_at file (at + 4) length) of_block with
      | Some _ as found -> found
      | None -> next ()
end

module Mp4 = struct
  let rec inside data path =
    match path with
    | [] -> Some data
    | name :: path ->
        let rec at i =
          let* length = number data i 4 in
          let* found = part data (i + 4) 4 in
          if length < 8 then None
          else if String.equal found name then
            (* The metadata's own has four bytes before what it holds. *)
            let skipped = if String.equal name "meta" then 12 else 8 in
            let* data = part data (i + skipped) (length - skipped) in
            inside data path
          else at (i + length)
        in
        at 0

  let rec read file at =
    let* header = read_at file at 16 in
    let* short = number header 0 4 in
    let* name = part header 4 4 in
    let* length = if short = 1 then number header 8 8 else Some short in
    if length < 8 then None
    else if String.equal name "moov" then
      let* data = read_at file (at + 8) (length - 8) in
      let* data = inside data [ "udta"; "meta"; "ilst"; "covr"; "data" ] in
      Option.bind (rest data 8) picture
    else read file (at + length)
end

let embedded path =
  let read file =
    let* header = read_at file 0 10 in
    let flac at =
      let* name = read_at file at 4 in
      if String.equal name "fLaC" then Flac.read file (at + 4) else None
    in
    if String.starts_with ~prefix:"ID3" header then
      match Id3.read file header with
      | Some _ as found -> found
      | None -> Option.bind (Id3.length header) flac
    else if Option.equal String.equal (part header 4 4) (Some "ftyp") then
      Mp4.read file 0
    else flac 0
  in
  match In_channel.with_open_bin path read with
  | found -> found
  | exception Sys_error _ -> None

let beside path =
  let folder = Filename.dirname path in
  List.concat_map
    (fun name ->
      List.concat_map
        (fun name ->
          List.map
            (fun ending -> Filename.concat folder (name ^ ending))
            [ ".jpg"; ".jpeg"; ".png" ])
        [ name; String.capitalize_ascii name ])
    [ "cover"; "folder"; "front"; "album" ]

type song = { artist : string; title : string }

let holds text ~part =
  Option.is_some
    (find (String.lowercase_ascii part) (String.lowercase_ascii text))

(* What a video's title says in brackets that is not the song's. *)
let of_video =
  [ "official"; "video"; "audio"; "lyric"; "visuali"; "remaster"; "hd"; "4k" ]

let rec without_brackets title =
  let rec from at =
    match String.index_from_opt title at '(' with
    | None -> title
    | Some left -> (
        match String.index_from_opt title left ')' with
        | None -> title
        | Some right ->
            let inside = String.sub title left (right - left) in
            if List.exists (fun part -> holds inside ~part) of_video then
              without_brackets
                (String.trim (String.sub title 0 left)
                ^ String.sub title (right + 1) (String.length title - right - 1)
                )
            else from right)
  in
  from 0

let song ~artist ~title =
  let title =
    String.map (function '[' -> '(' | ']' -> ')' | c -> c) title
    |> without_brackets |> String.trim
  in
  let between = " - " in
  let split =
    Option.map
      (fun at ->
        let after = at + String.length between in
        ( String.trim (String.sub title 0 at),
          String.trim (String.sub title after (String.length title - after)) ))
      (find between title)
  in
  let same a b =
    String.equal (String.lowercase_ascii a) (String.lowercase_ascii b)
  in
  match (artist, split) with
  | Some artist, Some (named, title) when same artist named -> { artist; title }
  | Some artist, (Some _ | None) -> { artist; title }
  | None, Some (artist, title) -> { artist; title }
  | None, None -> { artist = ""; title }

let escaped text =
  let b = Buffer.create (String.length text * 3) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' ->
          Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    text;
  Buffer.contents b

let musicbrainz { artist; title } =
  let quoted text =
    "\"" ^ String.map (function '"' | '\\' -> ' ' | c -> c) text ^ "\""
  in
  let query =
    Printf.sprintf "recording:%s AND artist:%s AND status:official"
      (quoted title) (quoted artist)
  in
  "https://musicbrainz.org/ws/2/recording?fmt=json&limit=5&query="
  ^ escaped query

(* Each text in [json] that goes after [before], up to a quotation mark. *)
let texts ~before json =
  let rec from at found =
    match find ~from:at before json with
    | None -> List.rev found
    | Some i -> (
        let start = i + String.length before in
        match String.index_from_opt json start '"' with
        | None -> List.rev found
        | Some stop -> from stop (String.sub json start (stop - start) :: found)
        )
  in
  from 0 []

(* A recording may be on many albums, and most have a cover. *)
let tried = 3

let musicbrainz_covers json =
  let is_id =
    String.for_all (function
      | '0' .. '9' | 'a' .. 'f' | '-' -> true
      | _ -> false)
  in
  texts ~before:{|"release-group":{"id":"|} json
  |> List.filter is_id
  |> List.fold_left
       (fun ids id ->
         if List.exists (String.equal id) ids then ids else ids @ [ id ])
       []
  |> List.filteri (fun i _id -> i < tried)
  |> List.map (fun id ->
      "https://coverartarchive.org/release-group/" ^ id ^ "/front-500")

let apple { artist; title } =
  "https://itunes.apple.com/search?entity=song&limit=5&term="
  ^ escaped (artist ^ " " ^ title)

let apple_cover { artist; title } json =
  (* One may credit a guest the other does not. *)
  let alike a b = holds a ~part:b || holds b ~part:a in
  let of_result result =
    let text name =
      match texts ~before:(Printf.sprintf {|"%s":"|} name) result with
      | text :: _ -> Some text
      | [] -> None
    in
    let* found_artist = text "artistName" in
    let* found_title = text "trackName" in
    let* url = text "artworkUrl100" in
    if alike found_artist artist && alike found_title title then
      let small = "100x100bb" in
      Some
        (match find small url with
        | Some at ->
            String.sub url 0 at ^ "600x600bb"
            ^ Option.value (rest url (at + String.length small)) ~default:""
        | None -> url)
    else None
  in
  let rec results at =
    match find ~from:at {|"wrapperType"|} json with
    | None -> None
    | Some start -> (
        let next = find ~from:(start + 1) {|"wrapperType"|} json in
        let stop = Option.value next ~default:(String.length json) in
        match of_result (String.sub json start (stop - start)) with
        | Some _ as url -> url
        | None -> results stop)
  in
  results 0

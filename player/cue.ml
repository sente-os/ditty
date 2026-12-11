type track = {
  number : int;
  title : string option;
  artist : string option;
  album : string option;
  file : string;
  from : int;
  until : int option;
}

(* A line's words, what is in quotes a word. *)
let words line =
  let b = Buffer.create 32 in
  let flush words =
    if Buffer.length b = 0 then words
    else
      let word = Buffer.contents b in
      Buffer.clear b;
      word :: words
  in
  let quoted, words =
    String.fold_left
      (fun (quoted, words) c ->
        match c with
        | '"' -> (not quoted, flush words)
        | (' ' | '\t' | '\r') when not quoted -> (quoted, flush words)
        | c ->
            Buffer.add_char b c;
            (quoted, words))
      (false, []) line
  in
  ignore (quoted : bool);
  List.rev (flush words)

let frames time =
  match List.map int_of_string_opt (String.split_on_char ':' time) with
  | [ Some minutes; Some seconds; Some frames ]
    when minutes >= 0 && seconds >= 0 && frames >= 0 ->
      Some ((((minutes * 60) + seconds) * 75) + frames)
  | _ -> None

(* Sheets older than UTF-8 are in Latin 1. *)
let utf_8 text =
  let text =
    if String.starts_with ~prefix:"\xef\xbb\xbf" text then
      String.sub text 3 (String.length text - 3)
    else text
  in
  if String.is_valid_utf_8 text then text
  else
    let b = Buffer.create (String.length text) in
    String.iter (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_char c)) text;
    Buffer.contents b

type reading = {
  file : string option;
  performer : string option;
  album : string option;
  current : track option;
  tracks : track list; (* The last first. *)
}

let read text =
  let finish r =
    match r.current with
    | Some track when track.from >= 0 ->
        { r with tracks = track :: r.tracks; current = None }
    | Some _ | None -> { r with current = None }
  in
  let line r line =
    match (words line, r.current) with
    | command :: rest, current -> (
        match (String.uppercase_ascii command, rest, current) with
        | "FILE", name :: _, _ -> { (finish r) with file = Some name }
        | "TRACK", number :: kind :: _, _ -> (
            let r = finish r in
            match
              ( int_of_string_opt ("0u" ^ number),
                r.file,
                String.uppercase_ascii kind )
            with
            | Some number, Some file, "AUDIO" ->
                {
                  r with
                  current =
                    Some
                      {
                        number;
                        title = None;
                        artist = r.performer;
                        album = r.album;
                        file;
                        from = -1;
                        until = None;
                      };
                }
            | _ -> r)
        | "TITLE", title :: _, Some track ->
            { r with current = Some { track with title = Some title } }
        | "TITLE", title :: _, None -> { r with album = Some title }
        | "PERFORMER", name :: _, Some track ->
            { r with current = Some { track with artist = Some name } }
        | "PERFORMER", name :: _, None -> { r with performer = Some name }
        | "INDEX", index :: time :: _, Some track -> (
            match (int_of_string_opt ("0u" ^ index), frames time) with
            | Some 1, Some from -> { r with current = Some { track with from } }
            | _ -> r)
        | _ -> r)
    | [], _ -> r
  in
  let whole =
    finish
      (List.fold_left line
         {
           file = None;
           performer = None;
           album = None;
           current = None;
           tracks = [];
         }
         (String.split_on_char '\n' (utf_8 text)))
  in
  let _last, tracks =
    List.fold_left
      (fun (next, tracks) (track : track) ->
        let until =
          match next with
          | Some (after : track)
            when String.equal after.file track.file && after.from > track.from
            ->
              Some after.from
          | Some _ | None -> None
        in
        (Some track, { track with until } :: tracks))
      (None, []) whole.tracks
  in
  tracks

let name ~sheet number = Printf.sprintf "%s#%02d" sheet number

let of_name name =
  match String.rindex_opt name '#' with
  | None -> None
  | Some at -> (
      let sheet = String.sub name 0 at in
      let number = String.sub name (at + 1) (String.length name - at - 1) in
      match int_of_string_opt ("0u" ^ number) with
      | Some number
        when String.equal
               (String.lowercase_ascii (Filename.extension sheet))
               ".cue" ->
          Some (sheet, number)
      | Some _ | None -> None)

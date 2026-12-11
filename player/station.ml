type t = { name : string; url : string; detail : string }
type error = [ `Station of [ `Unreadable ] ]

let error_to_string : error -> string = function
  | `Station `Unreadable -> "Radio Browser answered what Ditty cannot read."

let is_address path =
  let path = String.lowercase_ascii path in
  List.exists
    (fun prefix -> String.starts_with ~prefix path)
    [ "http://"; "https://" ]

let address text =
  let text = String.trim text in
  if
    is_address text
    && not
         (String.exists
            (function ' ' | '\t' | '\n' | '\r' -> true | _ -> false)
            text)
  then Some text
  else None

let address_name url =
  match String.split_on_char '/' url with
  | _scheme :: "" :: host :: _ -> host
  | _ -> url

(* Its path's ending, whatever is asked after it. *)
let ending url =
  let path =
    match String.index_opt url '?' with
    | Some at -> String.sub url 0 at
    | None -> url
  in
  String.lowercase_ascii (Filename.extension path)

let is_list url = List.exists (String.equal (ending url)) [ ".pls"; ".m3u" ]

let address_in text =
  List.find_map
    (fun line ->
      let line = String.trim line in
      match address line with
      | Some _ as found -> found
      | None -> (
          match String.index_opt line '=' with
          | Some at
            when String.starts_with ~prefix:"file" (String.lowercase_ascii line)
            ->
              address (String.sub line (at + 1) (String.length line - at - 1))
          | Some _ | None -> None))
    (String.split_on_char '\n' text)

let limit = 40

let search words =
  let ask by =
    Printf.sprintf
      "https://all.api.radio-browser.info/csv/stations/search?limit=%d&order=clickcount&reverse=true&hidebroken=true%s"
      limit by
  in
  match String.trim words with
  | "" -> [ ask "" ]
  | words ->
      let words = Cover.escaped words in
      List.map
        (fun by -> ask (Printf.sprintf "&%s=%s" by words))
        [ "name"; "tag"; "country" ]

(* A field may be quoted, and then holds commas, lines and, doubled, quotation
   marks. *)
let csv text =
  let length = String.length text in
  let b = Buffer.create 64 in
  let field () =
    let field = Buffer.contents b in
    Buffer.clear b;
    field
  in
  let rec plain row rows at =
    if at >= length then
      match (row, Buffer.length b) with
      | [], 0 -> List.rev rows
      | row, _ -> List.rev (List.rev (field () :: row) :: rows)
    else
      match text.[at] with
      | ',' -> plain (field () :: row) rows (at + 1)
      | '\n' -> plain [] (List.rev (field () :: row) :: rows) (at + 1)
      | '\r' -> plain row rows (at + 1)
      | '"' when Buffer.length b = 0 -> quoted row rows (at + 1)
      | c ->
          Buffer.add_char b c;
          plain row rows (at + 1)
  and quoted row rows at =
    if at >= length then plain row rows at
    else
      match text.[at] with
      | '"' when at + 1 < length && text.[at + 1] = '"' ->
          Buffer.add_char b '"';
          quoted row rows (at + 2)
      | '"' -> plain row rows (at + 1)
      | c ->
          Buffer.add_char b c;
          quoted row rows (at + 1)
  in
  plain [] [] 0

(* One line of text, whatever its station called itself. *)
let line text =
  String.map (fun c -> if Char.code c < 32 then ' ' else c) text
  |> String.split_on_char ' '
  |> List.filter (fun word -> not (String.equal word ""))
  |> String.concat " "

let of_row columns row =
  let rec get columns row name =
    match (columns, row) with
    | column :: _, field :: _ when String.equal column name -> field
    | _ :: columns, _ :: row -> get columns row name
    | [], _ | _, [] -> ""
  in
  let get name = line (get columns row name) in
  let url = match get "url_resolved" with "" -> get "url" | url -> url in
  let styles =
    String.split_on_char ',' (get "tags")
    |> List.map String.trim
    |> List.filter (fun tag -> not (String.equal tag ""))
    |> List.take 3 |> String.concat ", "
  in
  let sound =
    match (get "codec", get "bitrate") with
    | ("" | "UNKNOWN"), _ -> ""
    | codec, ("" | "0") -> codec
    | codec, kbps -> Printf.sprintf "%s %s kbit/s" codec kbps
  in
  let name = match get "name" with "" -> address_name url | name -> name in
  if Option.is_none (address url) || String.equal (get "hls") "1" then None
  else
    Some
      {
        name;
        url;
        detail =
          List.filter
            (fun text -> not (String.equal text ""))
            [ get "country"; styles; sound ]
          |> String.concat " · ";
      }

let of_answer text =
  match csv text with
  | columns :: rows when List.exists (String.equal "url_resolved") columns ->
      Ok (List.filter_map (of_row columns) rows)
  | _ -> Error (`Station `Unreadable)

let merged found =
  let seen = Hashtbl.create 64 in
  List.filter
    (fun { url; _ } ->
      let fresh = not (Hashtbl.mem seen url) in
      Hashtbl.replace seen url ();
      fresh)
    (List.concat found)

let said text =
  let start = "StreamTitle='" in
  Option.bind (Cover.find start text) (fun at ->
      let from = at + String.length start in
      let until =
        match Cover.find ~from "';" text with
        | Some until -> until
        | None ->
            let length = String.length text in
            if length > from && text.[length - 1] = '\'' then length - 1
            else length
      in
      match line (String.sub text from (until - from)) with
      | "" | "-" -> None
      | title -> Some title)

let parts title =
  match Cover.find " - " title with
  | Some at when at > 0 ->
      ( Some (String.sub title 0 at),
        String.sub title (at + 3) (String.length title - at - 3) )
  | Some _ | None -> (None, title)

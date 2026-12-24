type t = { name : string; url : string; detail : string; logo : string option }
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

let genres =
  [
    ("Pop", "pop");
    ("Rock", "rock");
    ("Classic rock", "classic rock");
    ("Alternative", "alternative");
    ("Indie", "indie");
    ("Metal", "metal");
    ("Punk", "punk");
    ("Electronic", "electronic");
    ("Dance", "dance");
    ("House", "house");
    ("Techno", "techno");
    ("Trance", "trance");
    ("Hip hop", "hip hop");
    ("R&B", "r&b");
    ("Soul", "soul");
    ("Funk", "funk");
    ("Reggae", "reggae");
    ("Latin", "latin");
    ("Jazz", "jazz");
    ("Blues", "blues");
    ("Classical", "classical");
    ("Country", "country");
    ("Folk", "folk");
    ("Ambient", "ambient");
    ("Chillout", "chillout");
    ("Lounge", "lounge");
    ("60s", "60s");
    ("70s", "70s");
    ("80s", "80s");
    ("90s", "90s");
    ("Oldies", "oldies");
    ("Christmas", "christmas");
    ("News", "news");
    ("Talk", "talk");
    ("Sports", "sports");
    ("Christian", "christian");
  ]

(* Those of a hundred stations or more, as they are called every day, which
   Radio Browser's names are not. *)
let countries =
  [
    ("Albania", "AL");
    ("Argentina", "AR");
    ("Australia", "AU");
    ("Austria", "AT");
    ("Belgium", "BE");
    ("Bolivia", "BO");
    ("Bosnia and Herzegovina", "BA");
    ("Brazil", "BR");
    ("Bulgaria", "BG");
    ("Canada", "CA");
    ("Chile", "CL");
    ("China", "CN");
    ("Colombia", "CO");
    ("Croatia", "HR");
    ("Czechia", "CZ");
    ("Denmark", "DK");
    ("Dominican Republic", "DO");
    ("Ecuador", "EC");
    ("Estonia", "EE");
    ("Finland", "FI");
    ("France", "FR");
    ("Germany", "DE");
    ("Ghana", "GH");
    ("Greece", "GR");
    ("Honduras", "HN");
    ("Hungary", "HU");
    ("India", "IN");
    ("Indonesia", "ID");
    ("Ireland", "IE");
    ("Israel", "IL");
    ("Italy", "IT");
    ("Japan", "JP");
    ("Kenya", "KE");
    ("Kuwait", "KW");
    ("Latvia", "LV");
    ("Lebanon", "LB");
    ("Lithuania", "LT");
    ("Mexico", "MX");
    ("Moldova", "MD");
    ("Nepal", "NP");
    ("Netherlands", "NL");
    ("New Zealand", "NZ");
    ("Nigeria", "NG");
    ("Norway", "NO");
    ("Paraguay", "PY");
    ("Peru", "PE");
    ("Philippines", "PH");
    ("Poland", "PL");
    ("Portugal", "PT");
    ("Romania", "RO");
    ("Russia", "RU");
    ("Serbia", "RS");
    ("Slovakia", "SK");
    ("Slovenia", "SI");
    ("South Africa", "ZA");
    ("Spain", "ES");
    ("Sweden", "SE");
    ("Switzerland", "CH");
    ("Taiwan", "TW");
    ("Thailand", "TH");
    ("Türkiye", "TR");
    ("Uganda", "UG");
    ("Ukraine", "UA");
    ("United Arab Emirates", "AE");
    ("United Kingdom", "GB");
    ("United States", "US");
    ("Uruguay", "UY");
    ("Venezuela", "VE");
  ]

type question =
  | Popular
  | Genre of string
  | Country of string
  | Words of string

let page_size = 60

let ask question ~page =
  let by what =
    Printf.sprintf
      "https://all.api.radio-browser.info/csv/stations/search?limit=%d&offset=%d&order=clickcount&reverse=true&hidebroken=true%s"
      page_size (page * page_size) what
  in
  match question with
  | Popular -> [ by "" ]
  | Genre tag -> [ by ("&tagExact=true&tag=" ^ Cover.escaped tag) ]
  | Country code -> [ by ("&countrycode=" ^ Cover.escaped code) ]
  | Words words ->
      let words = Cover.escaped words in
      List.map
        (fun field -> by (Printf.sprintf "&%s=%s" field words))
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

(* What a row has under a column's name, or nothing. *)
let field columns row name =
  let rec get columns row =
    match (columns, row) with
    | column :: _, field :: _ when String.equal column name -> field
    | _ :: columns, _ :: row -> get columns row
    | [], _ | _, [] -> ""
  in
  line (get columns row)

let of_row columns row =
  let get = field columns row in
  let url = match get "url_resolved" with "" -> get "url" | url -> url in
  let styles =
    String.split_on_char ',' (get "tags")
    |> List.map String.trim
    |> List.filter (fun tag -> not (String.equal tag ""))
    |> List.take 3 |> String.concat ", "
  in
  let country =
    let code = get "countrycode" in
    Option.fold
      (List.find_opt (fun (_, known) -> String.equal known code) countries)
      ~none:(get "country") ~some:fst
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
            [ country; styles; sound ]
          |> String.concat " · ";
        logo = address (get "favicon");
      }

type answer = { stations : t list; last : bool }

let of_answer text =
  match csv text with
  (* Nothing found is told by nothing, without the columns' names. *)
  | [] -> Ok { stations = []; last = true }
  | columns :: rows when List.exists (String.equal "url_resolved") columns ->
      Ok
        {
          stations = List.filter_map (of_row columns) rows;
          last = List.length rows < page_size;
        }
  | _ -> Error (`Station `Unreadable)

let count_urls =
  List.map
    (fun what ->
      Printf.sprintf
        "https://all.api.radio-browser.info/csv/%s?limit=500&order=stationcount&reverse=true&hidebroken=true"
        what)
    [ "countries"; "tags" ]

let counts text =
  match csv text with
  | columns :: rows ->
      List.filter_map
        (fun row ->
          let get = field columns row in
          let key =
            match get "iso_3166_1" with "" -> get "name" | code -> code
          in
          Option.map
            (fun count -> (key, count))
            (int_of_string_opt (get "stationcount")))
        rows
  | [] -> []

let kept_columns = [ "name"; "url"; "detail"; "logo" ]

let to_file stations =
  let quoted text =
    "\"" ^ String.concat "\"\"" (String.split_on_char '"' text) ^ "\""
  in
  let row fields = String.concat "," fields ^ "\n" in
  String.concat ""
    (row kept_columns
    :: List.map
         (fun { name; url; detail; logo } ->
           row
             (List.map quoted
                [ name; url; detail; Option.value logo ~default:"" ]))
         stations)

let of_file text =
  match csv text with
  | columns :: rows ->
      List.filter_map
        (fun row ->
          let get = field columns row in
          Option.map
            (fun url ->
              {
                name = get "name";
                url;
                detail = get "detail";
                logo = address (get "logo");
              })
            (address (get "url")))
        rows
  | [] -> []

let is_among stations { url; _ } =
  List.exists (fun (s : t) -> String.equal s.url url) stations

let without { url; _ } =
  List.filter (fun (s : t) -> not (String.equal s.url url))

let most_recent = 50

let heard station before =
  List.take most_recent (station :: without station before)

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

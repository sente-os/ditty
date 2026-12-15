module Titles = Titles
module Client = Spindle_client

type listener = {
  named : string -> unit;
  kbps : int -> unit;
  sound : string -> bool;
  says : string -> unit;
}

(* How an answer ended: all of a file, refused, unwanted, or cut off, and
   why. *)
type ended = Whole | Refused of string | Unwanted | Cut of string

let no_station = "There is no station at that address."

let field headers name =
  List.find_map
    (fun (n, value) ->
      if String.equal (String.lowercase_ascii n) name then
        Some (String.trim value)
      else None)
    headers

let number headers name =
  Int.max 0
    (Option.value ~default:0
       (Option.bind (field headers name) int_of_string_opt))

let contains ~part text =
  let n = String.length part in
  let rec at i =
    i + n <= String.length text
    && (String.equal (String.sub text i n) part || at (i + 1))
  in
  at 0

(* A page or a playlist is no sound. *)
let is_sound headers =
  match Option.map String.lowercase_ascii (field headers "content-type") with
  | Some kind ->
      not
        (String.starts_with ~prefix:"text/" kind
        || contains ~part:"mpegurl" kind)
  | None -> true

(* What an answer sends, read by [next]. *)
let hear listener ~came ~status ~headers next =
  if status >= 400 then Refused (Printf.sprintf "It answered %d." status)
  else if not (is_sound headers) then Refused no_station
  else (
    Option.iter listener.named (field headers "icy-name");
    (match number headers "icy-br" with 0 -> () | kbps -> listener.kbps kbps);
    let titles = Titles.create ~every:(number headers "icy-metaint") in
    let wanted = function
      | Titles.Sound sound ->
          came := true;
          listener.sound sound
      | Says text ->
          listener.says text;
          true
    in
    let rec go () =
      match next () with
      | Error why -> Cut why
      (* One that says how long it is, is a file. *)
      | Ok `End ->
          if !came && number headers "content-length" > 0 then Whole
          else Cut "It sent nothing."
      | Ok (`Data data) ->
          if List.for_all wanted (Titles.add titles data) then go ()
          else Unwanted
    in
    go ())

let connecting = Mtime.Span.(15 * s)
let silence = Mtime.Span.(20 * s)
let asking = ("Icy-MetaData", "1")

exception Gone of string

(* A station of SHOUTcast's first kind answers "ICY 200 OK", which is no HTTP
   and the client refuses, so it is asked again here. *)
let ask_as_shoutcast ~net ~mono_clock listener ~came uri =
  let within = Eio.Time.Timeout.run_exn in
  let limit span = Eio.Time.Timeout.v mono_clock span in
  let host = Option.value (Uri.host uri) ~default:"" in
  let port = Option.value (Uri.port uri) ~default:80 in
  match
    Eio.Switch.run @@ fun sw ->
    let flow, reader, status, headers =
      within (limit connecting) @@ fun () ->
      let address =
        match
          Eio.Net.getaddrinfo_stream net host ~service:(Int.to_string port)
        with
        | address :: _ -> address
        | [] -> raise (Gone "Its server could not be found.")
      in
      let flow = Eio.Net.connect ~sw net address in
      Eio.Flow.copy_string
        (Printf.sprintf
           "GET %s HTTP/1.0\r\nHost: %s\r\nUser-Agent: Ditty\r\n%s: %s\r\n\r\n"
           (Uri.path_and_query uri) host (fst asking) (snd asking))
        flow;
      let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
      let status =
        match String.split_on_char ' ' (Eio.Buf_read.line reader) with
        | "ICY" :: status :: _ ->
            Option.value (int_of_string_opt status) ~default:500
        | _ -> raise (Gone no_station)
      in
      let rec headers () =
        match Eio.Buf_read.line reader with
        | "" -> []
        | line -> (
            match String.index_opt line ':' with
            | None -> headers ()
            | Some at ->
                ( String.sub line 0 at,
                  String.sub line (at + 1) (String.length line - at - 1) )
                :: headers ())
      in
      (flow, reader, status, headers ())
    in
    let heard =
      hear listener ~came ~status ~headers (fun () ->
          match
            within (limit silence) @@ fun () ->
            Eio.Buf_read.ensure reader 1;
            Eio.Buf_read.take (Eio.Buf_read.buffered_bytes reader) reader
          with
          | data -> Ok (`Data data)
          | exception End_of_file -> Ok `End)
    in
    Eio.Flow.close flow;
    heard
  with
  | heard -> heard
  | exception Gone why -> Cut why
  | exception
      ( Eio.Time.Timeout | Eio.Io _ | End_of_file
      | Eio.Buf_read.Buffer_limit_exceeded ) ->
      Cut "Its server does not answer."

let why : Client.error -> string = function
  | `Unsent (`Lookup, _) | `Lost (`Lookup, _) ->
      "Its server could not be found."
  | `Unsent ((`Connect | `Timeout), _) | `Lost ((`Connect | `Timeout), _) ->
      "Its server does not answer."
  | `Unsent (`Certificate, _) | `Lost (`Certificate, _) ->
      "Its server's certificate is not valid."
  | e -> Client.error_to_string e ^ "."

let ask web ~net ~mono_clock listener ~came url =
  let address, headers = Guitype_web.request url in
  match
    Client.stream (Guitype_web.client web) ~connect_timeout:connecting
      ~timeout:Mtime.Span.(35 * s)
      ~read_timeout:silence ~headers:(asking :: headers) `GET address
      (fun (answer : Client.Body.t Client.response) ->
        hear listener ~came ~status:(Spindle_http.Status.to_int answer.status)
          ~headers:answer.headers (fun () ->
            Result.map_error why (Client.Body.read answer.body)))
  with
  | Ok ended -> ended
  | Error (`Lost (`Unreadable, _))
    when String.equal
           (Option.value (Uri.scheme (Uri.of_string address)) ~default:"")
           "http" ->
      ask_as_shoutcast ~net ~mono_clock listener ~came (Uri.of_string address)
  | Error e -> Cut (why e)

(* Lookups fail often in a VM. *)
let tries = 5
let tries_again = 10

let listen web ~net ~mono_clock listener url =
  let rec go ~ever ~failed =
    let came = ref false in
    let ended = ask web ~net ~mono_clock listener ~came url in
    let ever = ever || !came in
    let failed = if !came then 0 else failed + 1 in
    match ended with
    | Whole -> "It ended."
    | Unwanted -> "It was stopped."
    | Refused why when not ever -> why
    | Refused why | Cut why ->
        if failed >= if ever then tries_again else tries then why
        else (
          if ever then
            Eio.Time.Mono.sleep_span mono_clock
              (let seconds = Int.min (failed + 1) 5 in
               Mtime.Span.(seconds * s));
          if listener.sound "" then go ~ever ~failed else "It was stopped.")
  in
  go ~ever:false ~failed:0

(* Stations, of the test's own server. *)

module Titles = Radio.Titles

let said every stream ~size =
  let titles = Titles.create ~every in
  let rec go from =
    if from >= String.length stream then []
    else
      let size = Int.min size (String.length stream - from) in
      let parts = Titles.add titles (String.sub stream from size) in
      parts @ go (from + size)
  in
  List.fold_left
    (fun (sound, says) -> function
      | Titles.Sound more -> (sound ^ more, says)
      | Says text -> (sound, text :: says))
    ("", []) (go 0)

(* A title as a station sends it, its length first. *)
let title text =
  let sixteens = (String.length text + 15) / 16 in
  String.make 1 (Char.chr sixteens)
  ^ text
  ^ String.make ((sixteens * 16) - String.length text) '\000'

let heard = Alcotest.(pair string (list string))

let titles () =
  let stream =
    "abcd" ^ title "One" ^ "efgh\000ijkl" ^ title "Two, longer than it" ^ "mn"
  in
  List.iter
    (fun size ->
      Alcotest.check heard
        (Printf.sprintf "%d at a time" size)
        ("abcdefghijklmn", [ "Two, longer than it"; "One" ])
        (said 4 stream ~size))
    [ 1; 2; 3; 5; 7; 100 ];
  Alcotest.check heard "none told" ("abcd\001", []) (said 0 "abcd\001" ~size:2)

let about =
  {
    Guitype.App.name = "Ditty";
    version = "0";
    description = "";
    maker = "";
    since = 2026;
  }

type found = {
  sound : string;
  titles : string list;
  name : string;
  kbps : int;
  why : string;
  asked : int;
}

(* Listens until so much has come. *)
let listen ?(enough = max_int) answer =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and mono_clock = Eio.Stdenv.mono_clock env in
  let socket =
    Eio.Net.listen ~sw ~backlog:4 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let asked = ref 0 in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      while true do
        Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun client _address ->
            let request = Eio.Buf_read.of_flow ~max_size:8192 client in
            let rec head () =
              if not (String.equal (Eio.Buf_read.line request) "") then head ()
            in
            head ();
            incr asked;
            Eio.Flow.copy_string (answer !asked) client)
      done;
      `Stop_daemon);
  let url =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> Printf.sprintf "http://127.0.0.1:%d/" port
    | `Unix _ -> Alcotest.fail "no port"
  in
  let sound = Buffer.create 64 in
  let titles = ref [] and name = ref "" and kbps = ref 0 in
  let why =
    Radio.listen
      (Guitype_web.create ~sw ~net ~mono_clock ~about)
      ~net ~mono_clock
      {
        named = (fun said -> name := said);
        kbps = (fun said -> kbps := said);
        sound =
          (fun more ->
            Buffer.add_string sound more;
            Buffer.length sound < enough);
        says = (fun said -> titles := said :: !titles);
      }
      url
  in
  {
    sound = Buffer.contents sound;
    titles = !titles;
    name = !name;
    kbps = !kbps;
    why;
    asked = !asked;
  }

let head = "icy-name: A station\r\nicy-br: 128\r\nicy-metaint: 4\r\n\r\n"

let station status () =
  let found =
    listen ~enough:8 (fun _ ->
        status ^ "\r\n" ^ head ^ "abcd" ^ title "One" ^ "efgh")
  in
  Alcotest.(check string) "its sound" "abcdefgh" found.sound;
  Alcotest.(check (list string)) "what plays" [ "One" ] found.titles;
  Alcotest.(check string) "its name" "A station" found.name;
  Alcotest.(check int) "how well" 128 found.kbps

let again () =
  let found =
    listen ~enough:6 (fun _ ->
        "HTTP/1.0 200 OK\r\nContent-Type: audio/mpeg\r\n\r\nabc")
  in
  Alcotest.(check string) "cut off, reached again" "abcabc" found.sound;
  Alcotest.(check int) "asked" 2 found.asked

let refused answer expected () =
  let found = listen (fun _ -> answer) in
  Alcotest.(check string) "why" expected found.why;
  Alcotest.(check int) "asked once" 1 found.asked

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "radio"
    [
      ("titles", [ case "between the sound" titles ]);
      ( "station",
        [
          case "over HTTP" (station "HTTP/1.0 200 OK");
          case "of SHOUTcast's first" (station "ICY 200 OK");
          case "cut off" again;
          case "gone"
            (refused "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n"
               "It answered 404.");
          case "a page"
            (refused
               "HTTP/1.1 200 OK\r\n\
                Content-Type: text/html\r\n\
                Content-Length: 2\r\n\
                \r\n\
                hi"
               "There is no station at that address.");
          case "a file"
            (refused "HTTP/1.1 200 OK\r\nContent-Length: 4\r\n\r\nabcd"
               "It ended.");
        ] );
    ]

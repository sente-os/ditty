(* Ditty as a person meets it once installed: a song opened with it plays, and
   its item in Deskbar shows how far. *)

let program = "/boot/system/apps/Ditty"
let signature = "application/x-vnd.sente-ditty"

(* A tone, eight seconds of it: long enough to be seen to move. *)
let song =
  let rate = 22050 and seconds = 8 in
  let size = rate * seconds * 2 in
  let wav = Buffer.create (44 + size) in
  let int32 n = Buffer.add_int32_le wav (Int32.of_int n)
  and int16 = Buffer.add_int16_le wav in
  Buffer.add_string wav "RIFF";
  int32 (36 + size);
  Buffer.add_string wav "WAVEfmt ";
  int32 16;
  int16 1;
  int16 1;
  int32 rate;
  int32 (rate * 2);
  int16 2;
  int16 16;
  Buffer.add_string wav "data";
  int32 size;
  for i = 0 to (rate * seconds) - 1 do
    let turn = Float.of_int i *. 440. /. Float.of_int rate in
    int16 (Float.to_int (8000. *. Float.sin (2. *. Float.pi *. turn)))
  done;
  Buffer.contents wav

let until ~mono_clock ~seconds what is_so =
  let rec look () =
    if not (is_so ()) then (
      Eio.Time.Mono.sleep_span mono_clock Mtime.Span.(200 * ms);
      look ())
  in
  match
    Eio.Time.Timeout.run
      (Eio.Time.Timeout.v mono_clock Mtime.Span.(seconds * s))
      (fun () -> Ok (look ()))
  with
  | Ok () -> ()
  | Error `Timeout -> Alcotest.failf "not so in %d seconds: %s" seconds what

let quit hey running =
  (match Hey.ask hey signature "quit" with
  | Ok _ -> ()
  | Error e -> Alcotest.failf "asked to quit: %s" (Hey.error_to_string e));
  Eio.Process.await_exn running

(* Run so that it says on stderr what each of its controls shows: guitype's
   GUI_TRACE. *)
let start ~sw ~process_mgr ~said arguments =
  Eio.Process.spawn ~sw process_mgr
    ~env:(Array.append [| "GUI_TRACE=1" |] (Unix.environment ()))
    ~stderr:(Eio.Flow.buffer_sink said)
    (program :: arguments)

(* The small player's slider is the one control of Ditty's that has a value. *)
let place said =
  Buffer.contents said |> String.split_on_char '\n'
  |> List.filter_map (fun line ->
      Scanf.sscanf_opt line "%d value %f%!" (fun _id value -> value))
  |> List.fold_left (fun _before value -> Some value) None

let plays ~hey ~process_mgr ~mono_clock () =
  Eio.Switch.run @@ fun sw ->
  let until = until ~mono_clock ~seconds:20 and said = Buffer.create 4096 in
  let file = Filename.temp_file "tone" ".wav" in
  Out_channel.with_open_bin file (fun out -> output_string out song);
  let ditty = start ~sw ~process_mgr ~said [ file ] in
  let item = "View Ditty of Window Deskbar" in
  until "its item is in Deskbar" (fun () ->
      match Hey.ask hey "Deskbar" ("get Frame of " ^ item) with
      | Ok (Some (Rect _)) -> true
      | Ok _ | Error _ -> false);
  (match
     Hey.ask hey "Deskbar"
       ("let " ^ item ^ " do _MDN with screen_where=BPoint(1,1)")
   with
  | Ok _ -> ()
  | Error e -> Alcotest.failf "the click: %s" (Hey.error_to_string e));
  until "a click shows the small player, and where the song is" (fun () ->
      Option.is_some (place said));
  let before = Option.value (place said) ~default:0. in
  until "a second of the song is played" (fun () ->
      match place said with
      | Some now -> now >= before +. (1. /. 8.)
      | None -> false);
  quit hey ditty;
  Sys.remove file

let () =
  Eio_main.run @@ fun env ->
  let process_mgr = Eio.Stdenv.process_mgr env
  and mono_clock = Eio.Stdenv.mono_clock env in
  let hey = Hey.create ~process_mgr ~mono_clock in
  Alcotest.run "Ditty, installed"
    [
      ( "a song",
        [
          Alcotest.test_case "plays" `Quick
            (plays ~hey ~process_mgr ~mono_clock);
        ] );
    ]

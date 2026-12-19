module Bmp = Player.Bmp
module Face = Player.Face
module Skin = Player.Skin
module Frame_face = Player.Frame_face
module Cover = Player.Cover
module Playlist = Player.Playlist
module List_face = Player.List_face
module Station = Player.Station
module Equalizer_face = Player.Equalizer_face
module Spectrum = Player.Spectrum
module Preset = Player.Preset
module Picture = Guitype.Picture
module Museum = Player.Museum
module Portrait = Player.Portrait
module Skin_folder = Player.Skin_folder
module Cue = Player.Cue

let u16 b n = Buffer.add_uint16_le b n
let u32 b n = Buffer.add_int32_le b (Int32.of_int n)

let bmp ?(bits = 24) ?(compression = 0) ?(palette = []) ~width ~height data =
  let b = Buffer.create 64 in
  Buffer.add_string b "BM";
  u32 b 0;
  u32 b 0;
  u32 b (54 + (4 * List.length palette));
  u32 b 40;
  u32 b width;
  u32 b height;
  u16 b 1;
  u16 b bits;
  List.iter (u32 b) [ compression; 0; 0; 0; 0; 0 ];
  List.iter (u32 b) palette;
  Buffer.add_string b data;
  Buffer.contents b

let size = Alcotest.(result (pair int int) string)

let size_of data =
  match Bmp.decode data with
  | Ok p -> Ok (Picture.width p, Picture.height p)
  | Error (`Bmp _ as e) -> Error (Bmp.error_to_string e)

let bitmaps () =
  let check name expected data =
    Alcotest.check size name expected (size_of data)
  in
  check "whole" (Ok (2, 1)) (bmp ~width:2 ~height:1 "abcdef__");
  check "top down" (Ok (1, 2)) (bmp ~width:1 ~height:(-2) "abc_def_");
  check "cut short" (Ok (40, 40)) (bmp ~width:40 ~height:40 "abc");
  check "run-length encoded"
    (Ok (4, 1))
    (bmp ~bits:8 ~compression:1 ~palette:[ 0; 1 ] ~width:4 ~height:1
       "\004\001\000\001");
  (* A jump and a run far past the picture's edges. *)
  check "runs past its edges"
    (Ok (2, 2))
    (bmp ~bits:8 ~compression:1 ~width:2 ~height:2 "\000\002\255\255\255\001");
  check "of 4 bits"
    (Ok (3, 1))
    (bmp ~bits:4 ~palette:[ 0; 1 ] ~width:3 ~height:1 "\001\000\000\000");
  check "empty" (Error "the picture is not a bitmap") "";
  check "no width" (Error "the picture is not a bitmap")
    (bmp ~width:0 ~height:1 "");
  check "too large" (Error "the picture is too large")
    (bmp ~width:100_000 ~height:100_000 "");
  check "of 16 bits" (Error "the picture is not a bitmap")
    (bmp ~bits:16 ~width:1 ~height:1 "ab__")

let pixel = bmp ~width:1 ~height:1 "abc_"

let ok = function
  | Ok value -> value
  | Error why -> Alcotest.failf "the test's own zip: %s" why

let zip files =
  let archive =
    List.fold_left
      (fun archive (path, data) ->
        let file = ok (Zipc.File.deflate_of_binary_string data) in
        Zipc.add (ok (Zipc.Member.make ~path (File file))) archive)
      Zipc.empty files
  in
  ok (Zipc.to_binary_string archive)

let names =
  [
    "main";
    "titlebar";
    "cbuttons";
    "numbers";
    "playpaus";
    "monoster";
    "volume";
    "balance";
    "shufrep";
    "posbar";
    "text";
    "eqmain";
    "eq_ex";
    "pledit";
  ]

let whole = List.map (fun name -> (name ^ ".bmp", pixel)) names
let without name = List.filter (fun (n, _) -> not (String.equal n name)) whole

let read ?base data =
  match Skin.read ?base data with
  | Ok skin -> Ok skin
  | Error (`Skin _ as e) -> Error (Skin.error_to_string e)

let outcome ?base data = Result.map (fun _skin -> ()) (read ?base data)
let check_skin = Alcotest.(check (result unit string))

let skins () =
  check_skin "whole" (Ok ()) (outcome (zip whole));
  check_skin "in a folder, in capitals" (Ok ())
    (outcome
       (zip
          (List.map (fun (n, d) -> ("A/" ^ String.uppercase_ascii n, d)) whole)));
  check_skin "no skin" (Error "The file is not a skin.") (outcome "nothing");
  check_skin "nothing" (Error "The file is not a skin.") (outcome "");
  check_skin "a zip of something else" (Error "The file is not a skin.")
    (outcome (zip [ ("a.txt", "a") ]));
  let data = zip whole in
  check_skin "cut short" (Error "The file is not a skin.")
    (outcome (String.sub data 0 (String.length data / 2)));
  check_skin "lacking one" (Error "The skin has no text.bmp.")
    (outcome (zip (without "text.bmp")));
  check_skin "its balance is its volume" (Ok ())
    (outcome (zip (without "balance.bmp")));
  check_skin "unpacking to too much" (Error "The skin is too large.")
    (outcome
       (zip
          (("main.bmp", String.make (17 * 1024 * 1024) 'a')
          :: without "main.bmp")))

let a_skin_lacks_what_its_base_has () =
  match read (zip whole) with
  | Error why -> Alcotest.fail why
  | Ok base ->
      let wide = bmp ~width:2 ~height:1 "abcdef__" in
      let skin = read ~base (zip [ ("main.bmp", wide); ("text.bmp", "bad") ]) in
      let width sheet =
        Result.map (fun s -> Picture.width (Skin.picture s sheet)) skin
      in
      Alcotest.(check (result int string)) "its own" (Ok 2) (width Main);
      Alcotest.(check (result int string)) "the base's" (Ok 1) (width Text)

let a_frame_is_whole () =
  let covers skin name =
    let width = 301 and height = 173 in
    let seen = Array.make (width * height) false in
    let cover (box : Guitype.Pixel_canvas.box) =
      for y = box.y to box.y + box.height - 1 do
        for x = box.x to box.x + box.width - 1 do
          Alcotest.(check bool)
            (Printf.sprintf "%s: %d, %d is in it" name x y)
            true
            (x >= 0 && x < width && y >= 0 && y < height);
          seen.((y * width) + x) <- true
        done
      done
    in
    List.iter
      (function
        | Guitype.Pixel_canvas.Piece { from; x; y; _ } ->
            cover { x; y; width = from.width; height = from.height }
        | Fill (_, box) -> cover box
        | Write _ -> ())
      (Frame_face.draw skin ~title:"A FRAME" ~width ~height);
    cover (Frame_face.inside ~width ~height);
    Alcotest.(check bool) name true (Array.for_all Fun.id seen)
  in
  covers Player.Built_in.skin "from the playlist's";
  let gen = bmp ~width:194 ~height:109 (String.make (584 * 109) 'a') in
  (match read (zip (("gen.bmp", gen) :: whole)) with
  | Error why -> Alcotest.fail why
  | Ok skin ->
      Alcotest.(check bool) "read" true (Option.is_some (Skin.frame skin));
      covers skin "its own");
  let at x y =
    Frame_face.control_at Player.Built_in.skin ~width:301 ~height:173 ~x ~y
  in
  let is name want got =
    Alcotest.(check bool)
      name true
      (match ((want : Frame_face.control option), got) with
      | Some Close, Some Frame_face.Close
      | Some Full, Some Full
      | Some Inside, Some Inside
      | None, None ->
          true
      | (Some (Close | Full | Inside) | None), _ -> false)
  in
  is "close" (Some Close) (at 292 5);
  is "full" (Some Full) (at 282 5);
  is "inside" (Some Inside) (at 100 100);
  is "its edge" None (at 2 100)

let the_pointer_finds () =
  let at x y = Face.control_at ~shaded:false ~x ~y in
  let found name expected at =
    Alcotest.(check bool) name true (Option.equal Face.equal expected at)
  in
  found "Play" (Some Play) (at 39 88);
  found "its last pixel" (Some Play) (at 61 105);
  found "then Pause" (Some Pause) (at 62 88);
  found "nothing" None (at 0 50);
  found "past the edge" None (at (-1) 400);
  let value control x =
    Option.value (Face.value_at ~shaded:false control ~x) ~default:9.
  in
  let check = Alcotest.(check (float 0.001)) in
  check "silent" 0. (value Volume 0);
  check "loud" 1. (value Volume 400);
  check "left" (-1.) (value Balance 177);
  check "middle" 0. (value Balance (177 + 7 + 12));
  check "no slider" 9. (value Play 50)

let colours_are_read () =
  let skin text = read (zip (("pledit.txt", text) :: whole)) in
  let normal text =
    Result.map
      (fun s -> Guitype.Color.packed (Skin.colors s).normal)
      (skin text)
  in
  let check name expected text =
    Alcotest.(check (result int string)) name (Ok expected) (normal text)
  in
  check "named" 0x123456 "[Text]\r\nNormal=#123456\r\n";
  check "in capitals, without the mark" 0xabcdef "NORMAL=ABCDEF";
  check "Winamp's otherwise" 0x00ff00 "Normal=#12345\nnormal";
  check "no number" 0x00ff00 "Normal=#zzzzzz"

let a_list_steps () =
  let list =
    Playlist.add [ "/a/one.mp3"; "/two.mp3"; "/three.mp3" ] Playlist.empty
  in
  let step ?shuffle ?(repeat = false) by at =
    Playlist.step ~shuffle ~repeat by (Playlist.play at list)
  in
  let check name = Alcotest.(check (option int)) name in
  check "on" (Some 1) (step 1 0);
  check "past the end" None (step 1 2);
  check "around" (Some 0) (step ~repeat:true 1 2);
  check "around, back" (Some 2) (step ~repeat:true (-1) 0);
  check "any but itself" (Some 0) (step ~shuffle:(fun n -> n - 1) 1 1);
  check "none" None (Playlist.step ~shuffle:None ~repeat:true 1 Playlist.empty);
  check "nothing played" (Some 0)
    (Playlist.step ~shuffle:None ~repeat:false 1 list)

let songs_are_removed () =
  let list = Playlist.add [ "a"; "b"; "c" ] Playlist.empty in
  let left t = Playlist.to_m3u t in
  let check = Alcotest.(check (option int)) in
  let after = Playlist.(remove_selected (select 0 (play 2 list))) in
  Alcotest.(check string) "left" "b\nc\n" (left after);
  check "the current one moves" (Some 1) (Playlist.current after);
  let gone = Playlist.(remove_selected (select 2 (play 2 list))) in
  check "or goes" None (Playlist.current gone);
  Alcotest.(check string)
    "all" ""
    (left Playlist.(remove_selected (select_all list)));
  check "below the last" (Some 2)
    (Playlist.selected Playlist.(move_selection 9 (select 0 list)))

let a_strip_has_fewer () =
  let found name expected x =
    Alcotest.(check bool)
      name true
      (Option.equal Face.equal expected (Face.control_at ~shaded:true ~x ~y:5))
  in
  found "its button" (Some Face.Shade) 258;
  found "play" (Some Face.Play) 180;
  found "seeking" (Some Face.Position) 230;
  found "its title" None 60;
  let at control x =
    Option.value (Face.value_at ~shaded:true control ~x) ~default:9.
  in
  let check = Alcotest.(check (float 0.001)) in
  check "the song's end" 1. (at Face.Position 300);
  check "no volume" 9. (at Face.Volume 120);
  let value control x =
    Option.value (Equalizer_face.value_at control ~x) ~default:9.
  in
  check "but the equalizer's has" 1. (value Equalizer_face.Volume 300);
  check "and balance" (-1.) (value Equalizer_face.Balance 0);
  check "and no other" 9. (value Equalizer_face.Gain 0)

let an_m3u_is_read () =
  Alcotest.(check (list string))
    "songs"
    [ "/m/one.mp3"; "/two.mp3" ]
    (Playlist.paths_of_m3u ~folder:"/m"
       "#EXTM3U\r\n#EXTINF:1,One\r\none.mp3\r\n\r\n/two.mp3")

let sliders_slide () =
  let open_at y = Equalizer_face.(slide (Band 9) ~y flat) in
  let last y = List.nth_opt (open_at y).bands 9 in
  let check name expected y =
    Alcotest.(check (option (float 0.01))) name (Some expected) (last y)
  in
  check "top" 12. 0;
  check "bottom" (-12.) 400;
  check "near the middle" 0. 69;
  let text = Equalizer_face.to_string (open_at 0) in
  Alcotest.(check (option string))
    "kept" (Some text)
    (Option.map Equalizer_face.to_string (Equalizer_face.of_string text));
  Alcotest.(check bool)
    "spoilt" true
    (Option.is_none (Equalizer_face.of_string "on 1 2 nan"))

let the_list_scrolls () =
  let height = List_face.height_of ~rows:9 in
  let first y = List_face.first_at ~height ~length:30 ~y in
  Alcotest.(check int) "top" 0 (first 0);
  Alcotest.(check int) "bottom" (30 - List_face.rows ~height) (first 999);
  Alcotest.(check int) "short" 0 (List_face.first_at ~height ~length:3 ~y:999)

let tone hertz =
  Array.init Spectrum.window (fun i ->
      Float.sin (2. *. Float.pi *. hertz *. Float.of_int i /. 44100.))

let loudest bars =
  let best = ref 0 in
  Array.iteri (fun i level -> if level > bars.(!best) then best := i) bars;
  !best

let the_spectrum_hears () =
  let heard hertz = Spectrum.loudness ~rate:44100 (tone hertz) in
  let low = loudest (heard 100.) and high = loudest (heard 8000.) in
  Alcotest.(check bool) "a low tone" true (low < 5);
  Alcotest.(check bool) "a high tone" true (high > 14);
  Alcotest.(check bool) "full" true ((heard 8000.).(high) > 0.9);
  Alcotest.(check bool)
    "silence" true
    (Array.for_all (Float.equal 0.)
       (Spectrum.loudness ~rate:44100 (Array.make Spectrum.window 0.)));
  Alcotest.check_raises "another count"
    (Invalid_argument "Spectrum.magnitudes: not a window of samples") (fun () ->
      ignore (Spectrum.loudness ~rate:44100 [||] : float array));
  ignore (Spectrum.loudness ~rate:8000 (tone 100.) : float array)

let the_spectrum_falls () =
  let full = Spectrum.(next (Array.make bars 1.) silent) in
  let level = Alcotest.(check (float 0.001)) in
  level "up at once" 1. (Spectrum.bar full 0);
  let rec after n t =
    if n = 0 then t else after (n - 1) (Spectrum.next [||] t)
  in
  let later = after 5 full in
  Alcotest.(check bool) "down by steps" true (Spectrum.bar later 0 > 0.5);
  Alcotest.(check bool)
    "under its peak" true
    (Spectrum.peak later 0 > Spectrum.bar later 0);
  let rest = after 200 full in
  level "to nothing" 0. (Spectrum.peak rest 0);
  Alcotest.(check bool) "and rests" true (Spectrum.next [||] rest == rest);
  level "no such bar" 0. (Spectrum.bar full 99)

let presets_are_files () =
  let mine : Preset.t =
    {
      name = "Mine";
      gain = -12.;
      bands = List.init 10 (fun i -> Float.of_int i);
    }
  in
  let back = Preset.of_eqf (Preset.to_eqf mine) in
  Alcotest.(check (list string))
    "its name" [ "Mine" ]
    (List.map (fun (p : Preset.t) -> p.name) back);
  Alcotest.(check (list (list (float 0.2))))
    "its levels"
    [ mine.gain :: mine.bands ]
    (List.map (fun (p : Preset.t) -> p.gain :: p.bands) back);
  let count data = List.length (Preset.of_eqf data) in
  Alcotest.(check int) "nothing" 0 (count "");
  Alcotest.(check int) "another file" 0 (count (String.make 400 'a'));
  let data = Preset.to_eqf mine in
  Alcotest.(check int) "cut short" 0 (count (String.sub data 0 200));
  Alcotest.(check int)
    "two" 2
    (count (data ^ String.sub data 31 (String.length data - 31)));
  Alcotest.(check int)
    "a long name" 1
    (count (Preset.to_eqf { mine with name = String.make 999 'a' }));
  List.iter
    (fun (p : Preset.t) -> Alcotest.(check int) p.name 10 (List.length p.bands))
    Preset.built_in

let a_skin_colours_the_display () =
  let peak text =
    Result.map
      (fun s -> Guitype.Color.packed (Skin.visual s).peak)
      (read (zip (("viscolor.txt", text) :: whole)))
  in
  let check name expected text =
    Alcotest.(check (result int string)) name (Ok expected) (peak text)
  in
  let lines n =
    String.concat "\r\n"
      (List.init n (fun i -> Printf.sprintf "%d,2,3, // %d" i i))
  in
  check "all" 0x170203 (lines 24);
  check "more than all" 0x170203 (lines 99);
  check "Winamp's otherwise" 0x969696 (lines 3);
  check "spoilt" 0x969696 "1,2\n300,0,0,\nnothing"

let a_list_is_put_in_order () =
  let list = Playlist.add [ "/b"; "/c"; "/a" ] Playlist.empty in
  let m3u = Alcotest.(check string) in
  let current = Alcotest.(check (option int)) in
  let sorted = Playlist.(sort (fun s -> s.path) (select 0 (play 2 list))) in
  m3u "sorted" "/a\n/b\n/c\n" (Playlist.to_m3u sorted);
  current "the current one goes along" (Some 0) (Playlist.current sorted);
  current "and the selected" (Some 1) (Playlist.selected sorted);
  m3u "reversed" "/a\n/c\n/b\n" (Playlist.to_m3u (Playlist.reverse list));
  m3u "shuffled" "/c\n/a\n/b\n"
    (Playlist.to_m3u (Playlist.shuffle (fun _below -> 0) list));
  m3u "cropped" "/b\n"
    (Playlist.to_m3u (Playlist.crop (Playlist.select 0 list)));
  m3u "inverted" "/b\n"
    Playlist.(to_m3u (remove_selected (invert_selection (select 0 list))));
  m3u "filtered" "/c\n"
    (Playlist.to_m3u (Playlist.filter (fun s -> String.equal s.path "/c") list));
  let known = Playlist.described ~path:"/c" ~title:"C" ~seconds:90 list in
  Alcotest.(check int) "how long" 90 (Playlist.total known);
  Alcotest.(check int)
    "the selected" 0
    Playlist.(total_selected (select 0 known))

let songs_are_moved () =
  let list = Playlist.add [ "a"; "b"; "c"; "d"; "e" ] Playlist.empty in
  let check what order t =
    Alcotest.(check string)
      what order
      (String.concat "" (String.split_on_char '\n' (Playlist.to_m3u t)))
  in
  let open_ t = Playlist.(toggle 3 (select 1 t)) in
  check "one on" "bacde" Playlist.(move_selected 1 (select 0 list));
  check "one to the end" "acdeb" Playlist.(move_selected 9 (select 1 list));
  check "one back" "eabcd" Playlist.(move_selected (-4) (select 4 list));
  check "two back" "badce" (Playlist.move_selected (-1) (open_ list));
  check "two, no further than the last" "acbed"
    (Playlist.move_selected 7 (open_ list));
  check "none" "abcde" (Playlist.move_selected 1 list);
  check "nothing" "" (Playlist.move_selected 1 Playlist.empty);
  let moved = Playlist.(move_selected 2 (select 0 (play 0 list))) in
  Alcotest.(check (option int))
    "the current one goes along" (Some 2) (Playlist.current moved);
  Alcotest.(check (option int))
    "and stays selected" (Some 2) (Playlist.selected moved)

let several_are_selected () =
  let list = Playlist.add [ "a"; "b"; "c"; "d"; "e" ] Playlist.empty in
  let check what places t =
    Alcotest.(check (list int))
      what places
      (List.filter (Playlist.is_selected t) (List.init 5 Fun.id))
  in
  check "to it" [ 1; 2; 3 ] Playlist.(extend 3 (select 1 list));
  check "back from it" [ 0; 1 ] Playlist.(extend 0 (extend 3 (select 1 list)));
  check "it too" [ 1; 4 ] Playlist.(toggle 4 (select 1 list));
  check "or not" [ 1 ] Playlist.(toggle 4 (toggle 4 (select 1 list)));
  check "none there" [ 1 ] Playlist.(toggle 9 (extend 9 (select 1 list)));
  check "with none before" [ 2 ] (Playlist.extend 2 list)

let a_song_is_found () =
  let list =
    Playlist.add [ "/Blue Moon.mp3"; "/red.mp3" ] Playlist.empty
    |> Playlist.described ~path:"/red.mp3" ~title:"Elvis - Moon" ~seconds:1
  in
  let check what places words =
    Alcotest.(check (list int))
      what places
      (List.map fst (Playlist.find words list))
  in
  check "all" [ 0; 1 ] "";
  check "both" [ 0; 1 ] "MOON";
  check "by its title" [ 1 ] "moon elvis";
  check "by its file" [ 1 ] "red.mp3";
  check "none" [] "moon green"

let a_row_is_dragged () =
  let height = List_face.height_of ~rows:9 in
  let rows = List_face.rows ~height in
  let check = Alcotest.(check int) in
  check "the first" 0 (List_face.row_at ~height ~y:20);
  check "above" 0 (List_face.row_at ~height ~y:(-40));
  check "below" (rows - 1) (List_face.row_at ~height ~y:900);
  check "past the top" (-1) (List_face.past ~height ~y:19);
  check "among them" 0 (List_face.past ~height ~y:20);
  check "past the foot" 1 (List_face.past ~height ~y:(20 + (13 * rows)))

let header tags =
  let b = Buffer.create 64 in
  let text s =
    Buffer.add_int32_le b (Int32.of_int (String.length s));
    Buffer.add_string b s
  in
  Buffer.add_string b "OggS....\003vorbis";
  text "an encoder";
  Buffer.add_int32_le b (Int32.of_int (List.length tags));
  List.iter text tags;
  Buffer.contents b

let ogg_is_read () =
  let check name expected data =
    Alcotest.(check (list (pair string string)))
      name expected
      (Media_kit.Ogg_tags.read data)
  in
  let data = header [ "title=One"; "ARTIST=A=B"; "odd" ] in
  let both = [ ("TITLE", "One"); ("ARTIST", "A=B") ] in
  check "tags" both data;
  check "cut short" [ ("TITLE", "One") ] (String.sub data 0 50);
  check "nothing" [] "";
  check "too long" [] "\003vorbis\255\255\255\127"

let jpeg = "\xff\xd8\xff\xe0 a picture"

let be32 n =
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 (Int32.of_int n);
  Bytes.to_string b

(* ID3's synchsafe numbers are as plain ones below 128. *)
let id3 ?(version = 3) ?(flags = "\000") frames =
  "ID3"
  ^ String.make 1 (Char.chr version)
  ^ "\000" ^ flags
  ^ be32 (String.length frames)
  ^ frames

let id3_frame ?(flags = "\000\000") name data =
  name ^ be32 (String.length data) ^ flags ^ data

let apic ?(kind = "\003") picture =
  "\000image/jpeg\000" ^ kind ^ "\000" ^ picture

let atom name data = be32 (String.length data + 8) ^ name ^ data

let mp4 =
  atom "ftyp" "M4A \000\000\000\000"
  ^ atom "mdat" "sound"
  ^ atom "moov"
      (atom "mvhd" "0"
      ^ atom "udta"
          (atom "meta"
             ("\000\000\000\000" ^ atom "hdlr" "x"
             ^ atom "ilst"
                 (atom "covr"
                    (atom "data" ("\000\000\000\r\000\000\000\000" ^ jpeg))))))

let flac =
  let block =
    be32 3 ^ be32 10 ^ "image/jpeg" ^ be32 0 ^ String.make 16 '\000'
    ^ be32 (String.length jpeg)
    ^ jpeg
  in
  let header kind data =
    let n = String.length data in
    Printf.sprintf "%c\000%c%c" (Char.chr kind)
      (Char.chr (n lsr 8))
      (Char.chr (n land 255))
  in
  "fLaC" ^ header 0 "info" ^ "info" ^ header 0x86 block ^ block

let a_song_holds_its_cover () =
  let check name expected data =
    let path = Filename.temp_file "cover" ".song" in
    Out_channel.with_open_bin path (fun file -> output_string file data);
    let found = Cover.embedded path in
    Sys.remove path;
    Alcotest.(check (option string)) name expected found
  in
  let some = Some jpeg in
  check "an MP3" some
    (id3 (id3_frame "TIT2" "\000One" ^ id3_frame "APIC" (apic jpeg)));
  check "of version 2.2" some
    (id3 ~version:2
       (let data = "\000JPG\003\000" ^ jpeg in
        "PIC\000\000" ^ String.make 1 (Char.chr (String.length data)) ^ data));
  check "the front before another" some
    (id3
       (id3_frame "APIC" (apic ~kind:"\004" (jpeg ^ "!"))
       ^ id3_frame "APIC" (apic jpeg)));
  check "another without it"
    (Some (jpeg ^ "!"))
    (id3 (id3_frame "APIC" (apic ~kind:"\004" (jpeg ^ "!"))));
  check "a description of two bytes a letter" some
    (id3
       (id3_frame "APIC" ("\001image/jpeg\000\003\xff\xfea\000\000\000" ^ jpeg)));
  check "made safe for sound" some
    (id3 ~version:4
       (id3_frame ~flags:"\000\002" "APIC"
          (apic "\xff\000\xd8\xff\000\xe0 a picture")));
  check "a FLAC" some flac;
  check "with ID3 before it" some (id3 (id3_frame "TIT2" "\000One") ^ flac);
  check "an MP4" some mp4;
  check "no picture" None (id3 (id3_frame "APIC" (apic "a text")));
  check "none" None (id3 (id3_frame "TIT2" "\000One" ^ String.make 40 '\000'));
  check "cut short" None (String.sub (id3 (id3_frame "APIC" (apic jpeg))) 0 30);
  check "an MP4 cut short" None (String.sub mp4 0 60);
  check "empty" None "";
  Alcotest.(check (option string)) "no file" None (Cover.embedded "/nowhere")

let a_song_is_looked_for () =
  let check name (artist, title) ?by text =
    let song = Cover.song ~artist:by ~title:text in
    Alcotest.(check (pair string string))
      name (artist, title) (song.artist, song.title)
  in
  check "a video's" ("Grimes", "ACCELERANDO") ~by:"Grimes"
    "Grimes - ACCELERANDO (Official Music Video)";
  check "in square brackets" ("A", "B") ~by:"A" "B [Lyric Video]";
  check "brackets of its own" ("A", "B (Part 2)") ~by:"A" "B (Part 2)";
  check "unclosed" ("A", "B (Official") ~by:"A" "B (Official";
  check "by its file's name" ("A", "B") "A - B";
  check "another's name" ("A", "X - B") ~by:"A" "X - B";
  check "no artist" ("", "B") "B"

let a_cover_is_found () =
  let id = "088b3adf-bbda-488d-8b8d-f873093548a9" in
  let group id = Printf.sprintf {|{"release-group":{"id":"%s","x":1}}|} id in
  Alcotest.(check (list string))
    "MusicBrainz's"
    [ "https://coverartarchive.org/release-group/" ^ id ^ "/front-500" ]
    (Cover.musicbrainz_covers (group id ^ group id ^ group "../../x"));
  Alcotest.(check (list string))
    "none" []
    (Cover.musicbrainz_covers "{\"error\"");
  let song : Cover.song = { artist = "Grimes"; title = "Accelerando" } in
  let result artist title =
    Printf.sprintf
      {|{"wrapperType":"track","artistName":"%s","trackName":"%s","artworkUrl100":"https://a/%s/100x100bb.jpg"}|}
      artist title title
  in
  let check name expected json =
    Alcotest.(check (option string)) name expected (Cover.apple_cover song json)
  in
  check "Apple's, the song's own" (Some "https://a/ACCELERANDO/600x600bb.jpg")
    (result "Other" "Accelerando" ^ result "Grimes & VADAKIN" "ACCELERANDO");
  check "not another's" None (result "Grimes" "Genesis");
  check "nothing" None ""

let bitmaps_come_back () =
  let picture width height =
    Picture.make ~width ~height
      (String.init
         (width * height * 4)
         (fun i -> if i land 3 = 3 then '\255' else Char.chr (i * 37 land 255)))
  in
  List.iter
    (fun (width, height) ->
      let (p : Picture.t) = picture width height in
      match Bmp.decode (Bmp.encode p) with
      | Error (`Bmp _ as e) -> Alcotest.fail (Bmp.error_to_string e)
      | Ok q -> Alcotest.(check string) "its pixels" p.pixels q.pixels)
    [ (1, 1); (2, 3); (3, 2); (5, 1); (4, 4) ]

let a_skin_is_pictured () =
  let (p : Picture.t) = Portrait.draw Player.Built_in.skin in
  Alcotest.(check (pair int int)) "three windows" (275, 348) (p.width, p.height);
  let colours top =
    let of_row y =
      List.init p.width (fun x ->
          Int32.to_int (String.get_int32_le p.pixels (((y * p.width) + x) * 4)))
    in
    List.length
      (List.sort_uniq Int.compare
         (List.concat_map of_row (List.init 116 (fun y -> top + y))))
  in
  List.iter
    (fun top -> Alcotest.(check bool) "each is drawn" true (colours top > 3))
    [ 0; 116; 232 ]

let museum_page json =
  match Museum.page_of_string json with
  | Ok { skins; last } ->
      ( List.map
          (fun ({ id; name } : Museum.skin) -> (String.sub id 0 2, name))
          skins,
        last )
  | Error (`Museum _ as e) -> Alcotest.fail (Museum.error_to_string e)

let the_museum_is_read () =
  let id start = start ^ String.make 30 '0' in
  let node ?(nsfw = "false") id file =
    Printf.sprintf {|{"md5":"%s","filename":"%s","nsfw":%s}|} id file nsfw
  in
  let answer nodes =
    Printf.sprintf {|{"data":{"skins":{"nodes":[%s]}}}|}
      (String.concat "," nodes)
  in
  let check name expected nodes =
    Alcotest.(check (pair (list (pair string string)) bool))
      name expected
      (museum_page (answer nodes))
  in
  check "skins"
    ([ ("ab", "base-2.91"); ("cd", "Bento Classified") ], true)
    [ node (id "ab") "base-2.91.wsz"; node (id "cd") "Bento_Classified.ZIP" ];
  check "none" ([], true) [];
  check "one not for everyone, and ids that are none"
    ([ ("ab", "x") ], true)
    [
      node ~nsfw:"true" (id "cd") "y.wsz";
      node "../../etc/passwd" "z.wsz";
      node (id "AB") "w.wsz";
      node (id "ab") "x.wsz";
    ];
  check "escapes"
    ([ ("ab", {|a"b{"md5":"é|}) ], true)
    [ node (id "ab") {|a\"b{\"md5\":\"\u00e9|} ];
  check "a full page" ([], false)
    (List.init Museum.page_size (fun _ -> node ~nsfw:"true" (id "ab") "x"));
  check "one cut short" ([], true) [ {|{"md5":"ab|} ];
  List.iter
    (fun json ->
      Alcotest.(check bool)
        "unreadable" true
        (Result.is_error (Museum.page_of_string json)))
    [ ""; "<html>"; {|{"errors":[{"message":"no"}]}|} ]

let the_museum_is_asked () =
  let has url part = Option.is_some (Cover.find (Cover.escaped part) url) in
  let all = Museum.page ~search:" " 60 in
  Alcotest.(check bool) "all" true (has all "sort:MUSEUM" && has all "offset:60");
  let some = Museum.page ~search:{|a"){x}\|} 0 in
  Alcotest.(check bool)
    "some, whatever is typed" true
    (has some {|query:"a ){x} "|})

let in_a_folder f =
  let folder = Filename.temp_dir "ditty" "skins" in
  Fun.protect
    (fun () -> f folder)
    ~finally:(fun () ->
      Array.iter
        (fun name -> Sys.remove (Filename.concat folder name))
        (Sys.readdir folder);
      Sys.rmdir folder)

let former_files_are_dittys () =
  let home = Filename.temp_dir "ditty" "former" in
  let at place = Filename.concat home place in
  let make place = Sys.mkdir (at place) 0o755 in
  let write place text =
    Out_channel.with_open_bin (at place) (fun file -> output_string file text)
  in
  let read place = In_channel.with_open_bin (at place) In_channel.input_all in
  List.iter make
    [ "settings"; "data"; "cache"; "data/Music"; "data/Music/Skins" ];
  write "settings/Music settings" "loud";
  write "settings/Music playlist.m3u" "old";
  write "settings/AirAMP presets" "flat";
  write "settings/Music presets" "older";
  write "settings/Ditty playlist.m3u" "new";
  write "data/Music/Skins/Bento.wsz" "a skin";
  let folders : Player.Former_name.folders =
    { settings = at "settings"; data = at "data"; cache = at "cache" }
  in
  let move () =
    match Player.Former_name.move folders with
    | Ok () -> ()
    | Error (`Former_name _ as e) ->
        Alcotest.fail (Player.Former_name.error_to_string e)
  in
  move ();
  let check = Alcotest.(check string) in
  check "the settings" "loud" (read "settings/Ditty settings");
  check "the newer name's" "flat" (read "settings/Ditty presets");
  check "its own list kept" "new" (read "settings/Ditty playlist.m3u");
  check "the skins" "a skin" (read "data/Ditty/Skins/Bento.wsz");
  Alcotest.(check bool) "none left" false (Sys.file_exists (at "data/Music"));
  Alcotest.(check bool)
    "what there was none of" false
    (Sys.file_exists (at "cache/Ditty"));
  let moved place = Player.Former_name.path folders (at place) in
  check "the skin worn"
    (at "data/Ditty/Skins/Bento.wsz")
    (moved "data/Music/Skins/Bento.wsz");
  check "the skin worn before"
    (at "data/Ditty/Skins/Bento.wsz")
    (moved "data/AirAMP/Skins/Bento.wsz");
  check "another's file" (at "data/Musical/x.wsz") (moved "data/Musical/x.wsz");
  move ();
  check "once" "loud" (read "settings/Ditty settings")

let skins_are_kept () =
  in_a_folder @@ fun folder ->
  let keep name data =
    match Skin_folder.keep ~folder ~name data with
    | Ok { path; _ } -> Filename.basename path
    | Error (`Skin_folder _ as e) ->
        Alcotest.fail (Skin_folder.error_to_string e)
  in
  let check = Alcotest.(check string) in
  check "one" "Bento.wsz" (keep "Bento" "one");
  check "the same, named otherwise" "Bento.wsz" (keep "Other" "one");
  check "as a URL has it" "Blue Plasma 100%.wsz"
    (keep "Blue%20Plasma 100%" "from the web");
  Out_channel.with_open_bin (Filename.concat folder "Old%20Amp%2.wsz")
    (fun file -> output_string file "from before");
  Alcotest.(check bool)
    "another of its name" true
    (String.starts_with ~prefix:"Bento " (keep "Bento" "two"));
  check "no folder of its own" "_._a_b.wsz" (keep "../a/b" "three");
  check "without a name" "Skin.wsz" (keep " " "four");
  Out_channel.with_open_bin (Filename.concat folder "notes.txt") (fun _file ->
      ());
  Alcotest.(check (list string))
    "by name, the skins alone"
    [ "_._a_b"; "Bento"; "Blue Plasma 100%"; "Old Amp%2"; "Skin" ]
    (List.filter_map
       (fun ({ name; _ } : Skin_folder.file) ->
         if String.starts_with ~prefix:"Bento " name then None else Some name)
       (Skin_folder.files folder));
  Alcotest.(check int)
    "none where there is no folder" 0
    (List.length (Skin_folder.files (Filename.concat folder "none")));
  let long =
    Skin_folder.file_name (String.concat "" (List.init 200 (fun _ -> "é")))
  in
  Alcotest.(check bool)
    "cut between letters" true
    (String.is_valid_utf_8 long && String.length long <= 160);
  Alcotest.(check bool)
    "or an error" true
    (Result.is_error
       (Skin_folder.keep ~folder:(Filename.concat folder "none") ~name:"a" "b"))

let gapless = Alcotest.(pair int (option int))

let a_song_has_no_padding () =
  let module G = Media_kit.Gapless in
  let check name expected (g : G.t) =
    Alcotest.check gapless name expected (g.skip, g.count)
  in
  let none = (0, None) in
  (* A stereo MP3's first frame: 155 of them, 576 samples late, 807 over. *)
  let mp3 ?(tag = "Info") ?(encoder = "LAME") () =
    let b = Bytes.make 200 '\000' in
    let put at text = Bytes.blit_string text 0 b at (String.length text) in
    put 0 "\xff\xfb\x90\x00";
    put 36 tag;
    put 40 "\000\000\000\015";
    put 44 "\000\000\000\155";
    put 156 encoder;
    put 177 "\x24\x03\x27";
    Bytes.to_string b
  in
  check "an MP3's" (1105, Some ((155 * 1152) - 576 - 807)) (G.of_mp3 (mp3 ()));
  check "with no header" none (G.of_mp3 (mp3 ~tag:"    " ()));
  check "of an encoder that says nothing" none
    (G.of_mp3 (mp3 ~encoder:"None" ()));
  check "cut short" none (G.of_mp3 (String.sub (mp3 ()) 0 50));
  check "of nothing" none (G.of_mp3 "");
  let itunes =
    "iTunSMPB\000\000\000\132data\000\000\000\001\000\000\000\000 00000000 \
     00000840 000003A7 000000000002B419 00000000"
  in
  check "an M4A's" (2112, Some 177177) (G.of_mp4 itunes);
  check "with an edit list too" none (G.of_mp4 ("elst" ^ itunes));
  check "cut short in the numbers" none (G.of_mp4 (String.sub itunes 0 40));
  let page = "OggS\000\004\100\000\000\000\000\000\000\000" in
  check "an Ogg's" (0, Some 100) (G.of_ogg ~start:"" ~ending:("xx" ^ page));
  check "an Opus's" (0, Some 90)
    (G.of_ogg ~start:"OpusHead\001\002\010\000" ~ending:page);
  check "with no page" none (G.of_ogg ~start:"" ~ending:"OggS")

let a_sheet_is_read () =
  let read text =
    List.map
      (fun ({ number; title; artist; album; file; from; until } : Cue.track) ->
        ((number, file, (from, until)), (title, artist, album)))
      (Cue.read text)
  in
  let track =
    Alcotest.(
      pair
        (triple int string (pair int (option int)))
        (triple (option string) (option string) (option string)))
  in
  let check name = Alcotest.(check (list track)) name in
  check "songs"
    [
      ((1, "a b.flac", (0, Some 4650)), (Some "One", Some "Band", Some "Album"));
      ((2, "a b.flac", (4650, None)), (Some "Two", Some "Guest", Some "Album"));
      ((8, "c.wav", (0, None)), (None, Some "Band", Some "Album"));
    ]
    (read
       {|PERFORMER "Band"
TITLE "Album"
FILE "a b.flac" WAVE
  TRACK 01 AUDIO
    TITLE "One"
    INDEX 01 00:00:00
  TRACK 02 AUDIO
    TITLE "Two"
    PERFORMER "Guest"
    INDEX 00 01:00:00
    INDEX 01 01:02:00
FILE c.wav WAVE
  TRACK 08 AUDIO
    INDEX 01 00:00:00
  TRACK 09 MODE1/2352
    INDEX 01 00:00:00
|});
  check "nothing" [] (read "");
  check "a song with no place" []
    (read "FILE a WAVE\nTRACK 1 AUDIO\nINDEX 01 x:y:z");
  check "in Latin 1"
    [ ((1, "a", (75, None)), (Some "Caf\xc3\xa9", None, None)) ]
    (read
       "FILE a WAVE\r\nTRACK 1 AUDIO\r\nTITLE \"Caf\xe9\"\r\nINDEX 1 0:1:0\r\n");
  let of_name = Alcotest.(check (option (pair string int))) in
  of_name "its name"
    (Some ("/a/b.cue", 9))
    (Cue.of_name (Cue.name ~sheet:"/a/b.cue" 9));
  of_name "a file's is none" None (Cue.of_name "/a/b #1.mp3");
  of_name "nor a sheet's" None (Cue.of_name "/a/b.cue")

let songs_go_where_dropped () =
  let list =
    Playlist.add [ "/a.mp3"; "/b.mp3"; "/c.mp3" ] Playlist.empty
    |> Playlist.play 1 |> Playlist.select 2
  in
  let check name place expected =
    let list = Playlist.insert place [ "/x.mp3"; "/y.mp3" ] list in
    Alcotest.(check (pair string (option int)))
      name expected
      ( String.concat ""
          (List.init (Playlist.length list) (fun i ->
               Option.fold (Playlist.song list i) ~none:""
                 ~some:(fun (s : Playlist.song) -> s.title))),
        Playlist.current list )
  in
  check "first" 0 ("xyabc", Some 3);
  check "between" 1 ("axybc", Some 3);
  check "past the end" 9 ("abcxy", Some 1);
  Alcotest.(check string)
    "in none" "/x.mp3\n"
    (Playlist.to_m3u (Playlist.insert 4 [ "/x.mp3" ] Playlist.empty))

let stopped : Face.shown =
  {
    shaded = false;
    status = Stopped;
    title = "";
    scroll = 0;
    time = None;
    position = None;
    volume = 0.;
    balance = 0.;
    kbps = None;
    khz = None;
    stereo = None;
    shuffle = false;
    repeat = false;
    equalizer = false;
    playlist = false;
    heard = None;
    pressed = None;
  }

let what_is_left_is_shown () =
  let pieces time =
    List.length (Face.draw Player.Built_in.skin { stopped with time })
  in
  Alcotest.(check int)
    "with a minus"
    (pieces (Some 61) + 1)
    (pieces (Some (-61)));
  Alcotest.(check int) "four digits" (pieces None + 4) (pieces (Some 0));
  Alcotest.(check bool)
    "where it is clicked" true
    (Option.equal Face.equal (Some Face.Time)
       (Face.control_at ~shaded:false ~x:60 ~y:30))

let the_songs_heard_are_gone_back_through () =
  let list = Playlist.add [ "/a"; "/b"; "/c"; "/d" ] Playlist.empty in
  let back list =
    match Playlist.go_back list with
    | Some list -> list
    | None -> Alcotest.fail "none was heard"
  in
  let check name expected list =
    Alcotest.(check (option int)) name expected (Playlist.current list)
  in
  let heard =
    List.fold_left
      (fun list place -> Playlist.play place list)
      list [ 2; 0; 0; 3 ]
  in
  check "the one before" (Some 0) (back heard);
  check "and before" (Some 2) (back (back heard));
  Alcotest.(check bool)
    "no more" true
    (Option.is_none (Playlist.go_back (back (back heard))));
  check "one put elsewhere" (Some 3) (back (Playlist.reverse heard));
  check "not one removed" (Some 1)
    (back (Playlist.remove_selected (Playlist.select 0 heard)));
  Alcotest.(check bool)
    "nor one never heard" true
    (Option.is_none (Playlist.go_back list))

let a_song_is_repeated () =
  let list = Playlist.add [ "/a"; "/b" ] Playlist.empty in
  let check name expected repeat place =
    Alcotest.(check (option int))
      name expected
      (Playlist.following ~shuffle:None ~repeat (Playlist.play place list))
  in
  check "once, on" (Some 1) Once 0;
  check "once, past the last" None Once 1;
  check "all" (Some 0) All 1;
  check "one" (Some 1) One 1;
  Alcotest.(check (option int))
    "one, shuffled" (Some 0)
    (Playlist.following
       ~shuffle:(Some (fun _below -> 0))
       ~repeat:One (Playlist.play 0 list));
  Alcotest.(check (option int))
    "one, of none" None
    (Playlist.following ~shuffle:None ~repeat:One Playlist.empty);
  Alcotest.(check bool)
    "its button comes round" true
    (match Playlist.(next_repeat (next_repeat (next_repeat Once))) with
    | Once -> true
    | All | One -> false)

(* Whatever its size, its picture has no holes. *)
let a_wide_list_is_whole () =
  let module Canvas = Guitype.Pixel_canvas in
  let whole width height marks =
    let seen = Array.make (width * height) false in
    let cover ({ x; y; width = w; height = h } : Canvas.box) =
      for row = Int.max 0 y to Int.min height (y + h) - 1 do
        for column = Int.max 0 x to Int.min width (x + w) - 1 do
          seen.((row * width) + column) <- true
        done
      done
    in
    List.iter
      (function
        | Canvas.Piece { from; x; y; picture = _ } -> cover { from with x; y }
        | Fill (_, box) -> cover box
        | Write _ -> ())
      marks;
    Array.for_all Fun.id seen
  in
  let skin = Player.Built_in.skin in
  let height = List_face.height_of ~rows:9 in
  List.iter
    (fun wide ->
      let width = List_face.width_of wide in
      Alcotest.(check bool)
        "near what was asked" true
        (width >= 275 && (wide < 275 || Int.abs (width - wide) <= 13));
      Alcotest.(check bool)
        "whole" true
        (whole width height
           (List_face.draw skin Playlist.empty ~elapsed:None ~width ~height
              ~first:0));
      Alcotest.(check bool)
        "its strip too" true
        (whole width 14 (List_face.draw_strip skin Playlist.empty ~width));
      let at x y = List_face.control_at ~width ~height ~x ~y in
      let is what control =
        Alcotest.(check bool)
          what true
          (match (what, control) with
          | "size", Some List_face.Size
          | "close", Some List_face.Close
          | "list", Some List_face.List_file
          | "play", Some (List_face.Transport Face.Play)
          | "row", Some (List_face.Row 0) ->
              true
          | _ -> false)
      in
      is "size" (at (width - 5) (height - 5));
      is "close" (at (width - 8) 5);
      is "list" (at (width - 40) (height - 25));
      is "play" (at (width - 135) (height - 12));
      is "row" (at (width - 25) 22))
    [ -5; 0; 275; 300; 333; 512; 1000 ]

let the_stations_are_read () =
  let read text =
    Result.map
      (fun ({ stations; _ } : Station.answer) ->
        List.map
          (fun ({ name; url; detail; _ } : Station.t) -> [ name; url; detail ])
          stations)
      (Result.map_error Station.error_to_string (Station.of_answer text))
  in
  let check name expected text =
    Alcotest.(check (result (list (list string)) string))
      name expected (read text)
  in
  let head = "name,url,url_resolved,tags,country,codec,bitrate,hls\n" in
  check "none" (Ok []) head;
  check "unreadable" (Error "Radio Browser answered what Ditty cannot read.")
    "<html>";
  check "nothing" (Error "Radio Browser answered what Ditty cannot read.") "";
  check "one"
    (Ok
       [
         [
           "Jazz, \"hot\" FM";
           "http://a/b";
           "France · jazz, hot, old · MP3 128 kbit/s";
         ];
       ])
    (head
   ^ "\"Jazz, \"\"hot\"\"\n\
     \ FM\",http://x/,http://a/b,\"jazz,hot,,old,more\",France,MP3,128,0\r\n");
  check "what it does not say"
    (Ok [ [ "a:80"; "http://a:80/b"; "" ] ])
    (head ^ ",http://a:80/b,,,,UNKNOWN,0,0\n");
  check "its codec alone"
    (Ok [ [ "N"; "http://a"; "AAC" ] ])
    (head ^ "N,http://a,,,,AAC,0,0");
  check "not in pieces, nor elsewhere" (Ok [])
    (head ^ "A,http://a,,,,AAC,64,1\nB,file:///etc,,,,MP3,1,0\nC,,,,,,,\nD\n");
  let station url : Station.t = { name = url; url; detail = ""; logo = None } in
  Alcotest.(check (list string))
    "each once" [ "b"; "a"; "c" ]
    (List.map
       (fun (s : Station.t) -> s.url)
       (Station.merged
          [ [ station "b"; station "a" ]; []; [ station "a"; station "c" ] ]))

let the_stations_are_asked () =
  let ends question ~page =
    List.map
      (fun url ->
        match String.split_on_char '?' url with
        | [ _; asked ] ->
            List.filter
              (fun part ->
                not
                  (List.exists
                     (fun prefix -> String.starts_with ~prefix part)
                     [ "limit="; "order="; "reverse="; "hidebroken=" ]))
              (String.split_on_char '&' asked)
            |> String.concat " "
        | _ -> url)
      (Station.ask question ~page)
  in
  let check name expected question ~page =
    Alcotest.(check (list string)) name expected (ends question ~page)
  in
  check "those most heard" [ "offset=0" ] Popular ~page:0;
  check "the next" [ "offset=60" ] Popular ~page:1;
  check "a genre"
    [ "offset=0 tagExact=true tag=hip%20hop" ]
    (Genre "hip hop") ~page:0;
  check "a country" [ "offset=120 countrycode=FR" ] (Country "FR") ~page:2;
  check "words"
    [ "offset=0 name=r%26b"; "offset=0 tag=r%26b"; "offset=0 country=r%26b" ]
    (Words "r&b") ~page:0

let the_stations_are_kept () =
  let station ?logo name : Station.t =
    {
      name;
      url = "http://a/" ^ Digest.to_hex (Digest.string name);
      detail = "France · \"hot\", old";
      logo;
    }
  in
  let kept = [ station ~logo:"http://a/b.png" "One, \"1\""; station "Two" ] in
  let names = List.map (fun (s : Station.t) -> s.name) in
  let again = Station.of_file (Station.to_file kept) in
  Alcotest.(check bool) "all of each" true (List.equal ( = ) kept again);
  Alcotest.(check (list string)) "none" [] (names (Station.of_file ""));
  Alcotest.(check (list string))
    "heard again, first" [ "Two"; "One" ]
    (names (Station.heard (station "Two") [ station "One"; station "Two" ]));
  Alcotest.(check int)
    "so many" 50
    (List.length
       (Station.heard (station "new")
          (List.init 60 (fun i -> station (string_of_int i)))))

let a_station_says_what_plays () =
  let check name expected text =
    Alcotest.(check (option string)) name expected (Station.said text)
  in
  check "a song" (Some "Nina - Don't; stop")
    "StreamTitle='Nina - Don't; stop';StreamUrl='http://x';";
  check "cut off" (Some "Nina") "StreamTitle='Nina'";
  check "no end" (Some "Nin") "StreamTitle='Nin";
  check "nothing" None "StreamTitle='';";
  check "nor so" None "StreamUrl='x';";
  let parts name expected title =
    Alcotest.(check (pair (option string) string))
      name expected (Station.parts title)
  in
  parts "both" (Some "A", "B - C") "A - B - C";
  parts "a title" (None, "News") "News";
  parts "no artist" (None, " - B") " - B"

let addresses_are_known () =
  let check name expected text =
    Alcotest.(check (option string)) name expected (Station.address text)
  in
  check "pasted" (Some "HTTP://a/b?c") " HTTP://a/b?c\n";
  check "words" None "http jazz";
  check "with a space" None "http://a b";
  Alcotest.(check string)
    "its name" "a:80"
    (Station.address_name "http://a:80/b");
  Alcotest.(check bool) "a list" true (Station.is_list "http://a/b.PLS?x=1.mp3");
  Alcotest.(check bool) "none" false (Station.is_list "http://a.m3u.com/b");
  let first name expected text =
    Alcotest.(check (option string)) name expected (Station.address_in text)
  in
  first "in a pls" (Some "http://a/1")
    "[playlist]\r\nNumberOfEntries=1\r\nFile1=http://a/1\r\nTitle1=x";
  first "in an m3u" (Some "http://a/1")
    "#EXTM3U\n#EXTINF:-1,A\nhttp://a/1\nhttp://a/2";
  first "in neither" None "[playlist]\nTitle1=x"

let a_list_keeps_its_stations () =
  let url = "http://a:80/b" in
  let list = Playlist.add [ "/m/one.mp3"; url ] Playlist.empty in
  let title list =
    Option.map (fun (s : Playlist.song) -> s.title) (Playlist.song list 1)
  in
  Alcotest.(check (option string)) "unnamed" (Some "a:80") (title list);
  let list = Playlist.called "Jazz, FM" ~path:url list in
  Alcotest.(check (option string)) "named" (Some "Jazz, FM") (title list);
  let text = Playlist.to_m3u list in
  Alcotest.(check (list string))
    "its songs" [ "/m/one.mp3"; url ]
    (Playlist.paths_of_m3u ~folder:"/else" text);
  Alcotest.(check (list (pair string string)))
    "their names"
    [ (url, "Jazz, FM") ]
    (Playlist.stations_of_m3u text);
  Alcotest.(check (list (pair string string)))
    "a song's is its own" []
    (Playlist.stations_of_m3u
       "#EXTINF:1,One\n/m/one.mp3\nhttp://a\n#EXTINF:-1,\nhttp://b")

let list_beside_two () =
  Alcotest.(check int)
    "as the player and the equaliser"
    (2 * Player.Face.height ~shaded:false)
    List_face.beside_two;
  Alcotest.(check int)
    "its sides whole" List_face.beside_two
    (List_face.height_of ~rows:(List_face.rows ~height:List_face.beside_two))

let () =
  Alcotest.run "player"
    [
      ( "skins",
        [
          Alcotest.test_case "bitmaps" `Quick bitmaps;
          Alcotest.test_case "the playlist's height" `Quick list_beside_two;
          Alcotest.test_case "bitmaps come back" `Quick bitmaps_come_back;
          Alcotest.test_case "a skin is pictured" `Quick a_skin_is_pictured;
          Alcotest.test_case "the stations are read" `Quick
            the_stations_are_read;
          Alcotest.test_case "the stations are asked" `Quick
            the_stations_are_asked;
          Alcotest.test_case "the stations are kept" `Quick
            the_stations_are_kept;
          Alcotest.test_case "a station says what plays" `Quick
            a_station_says_what_plays;
          Alcotest.test_case "addresses are known" `Quick addresses_are_known;
          Alcotest.test_case "a list keeps its stations" `Quick
            a_list_keeps_its_stations;
          Alcotest.test_case "the museum is read" `Quick the_museum_is_read;
          Alcotest.test_case "the museum is asked" `Quick the_museum_is_asked;
          Alcotest.test_case "skins are kept" `Quick skins_are_kept;
          Alcotest.test_case "AirAMP's and Music's files are Ditty's" `Quick
            former_files_are_dittys;
          Alcotest.test_case "skins" `Quick skins;
          Alcotest.test_case "a frame is whole" `Quick a_frame_is_whole;
          Alcotest.test_case "a skin lacks what its base has" `Quick
            a_skin_lacks_what_its_base_has;
        ] );
      ( "face",
        [
          Alcotest.test_case "the pointer finds" `Quick the_pointer_finds;
          Alcotest.test_case "a strip has fewer" `Quick a_strip_has_fewer;
          Alcotest.test_case "what is left is shown" `Quick
            what_is_left_is_shown;
          Alcotest.test_case "sliders slide" `Quick sliders_slide;
          Alcotest.test_case "the list scrolls" `Quick the_list_scrolls;
          Alcotest.test_case "a wide list is whole" `Quick a_wide_list_is_whole;
          Alcotest.test_case "colours are read" `Quick colours_are_read;
          Alcotest.test_case "a skin colours the display" `Quick
            a_skin_colours_the_display;
          Alcotest.test_case "the spectrum hears" `Quick the_spectrum_hears;
          Alcotest.test_case "the spectrum falls" `Quick the_spectrum_falls;
          Alcotest.test_case "presets are files" `Quick presets_are_files;
        ] );
      ( "songs",
        [
          Alcotest.test_case "a list steps" `Quick a_list_steps;
          Alcotest.test_case "songs are removed" `Quick songs_are_removed;
          Alcotest.test_case "a list is put in order" `Quick
            a_list_is_put_in_order;
          Alcotest.test_case "songs are moved" `Quick songs_are_moved;
          Alcotest.test_case "several are selected" `Quick several_are_selected;
          Alcotest.test_case "a song is found" `Quick a_song_is_found;
          Alcotest.test_case "a row is dragged" `Quick a_row_is_dragged;
          Alcotest.test_case "songs go where dropped" `Quick
            songs_go_where_dropped;
          Alcotest.test_case "a song has no padding" `Quick
            a_song_has_no_padding;
          Alcotest.test_case "a sheet is read" `Quick a_sheet_is_read;
          Alcotest.test_case "the songs heard are gone back through" `Quick
            the_songs_heard_are_gone_back_through;
          Alcotest.test_case "a song is repeated" `Quick a_song_is_repeated;
          Alcotest.test_case "an M3U is read" `Quick an_m3u_is_read;
          Alcotest.test_case "a song holds its cover" `Quick
            a_song_holds_its_cover;
          Alcotest.test_case "a song is looked for" `Quick a_song_is_looked_for;
          Alcotest.test_case "a cover is found" `Quick a_cover_is_found;
          Alcotest.test_case "Ogg's tags are read" `Quick ogg_is_read;
        ] );
    ]

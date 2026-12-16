module Tag = Player.Tag

let tags =
  Alcotest.testable
    (fun f (t : Tag.t) ->
      Format.fprintf f "%S %S %S %S %S %S %S" t.title t.artist t.album t.year
        t.track t.genre t.comment)
    Tag.equal

let written =
  Alcotest.testable
    (fun f (w : Tag.written) ->
      Format.pp_print_string f
        (match w with In_place -> "in place" | Sound_moved -> "sound moved"))
    (fun a b ->
      match (a, b) with
      | Tag.In_place, Tag.In_place | Sound_moved, Sound_moved -> true
      | In_place, Sound_moved | Sound_moved, In_place -> false)

let some_tags : Tag.t =
  {
    title = "Copper and glass";
    artist = "Sente";
    album = "Field recordings";
    year = "2026";
    track = "7";
    genre = "Ambient";
    comment = "Recorded at night";
  }

(* Frames of MPEG sound, as far as a tag's reader can tell. *)
let sound =
  "\xff\xfb\x90\x64" ^ String.init 3000 (fun i -> Char.chr (i mod 251))

let be32 n = String.init 4 (fun i -> Char.chr ((n lsr (8 * (3 - i))) land 0xff))
let safe n = String.init 4 (fun i -> Char.chr ((n lsr (7 * (3 - i))) land 0x7f))
let le32 n = String.init 4 (fun i -> Char.chr ((n lsr (8 * i)) land 0xff))
let be24 n = String.init 3 (fun i -> Char.chr ((n lsr (8 * (2 - i))) land 0xff))

let frame ~version name data =
  match version with
  | 2 -> name ^ be24 (String.length data) ^ data
  | 3 -> name ^ be32 (String.length data) ^ "\000\000" ^ data
  | _ -> name ^ safe (String.length data) ^ "\000\000" ^ data

let id3 ?(padding = 0) ~version frames =
  let body = String.concat "" frames ^ String.make padding '\000' in
  "ID3"
  ^ String.make 1 (Char.chr version)
  ^ "\000\000"
  ^ safe (String.length body)
  ^ body

let latin1 text = "\000" ^ text
let cover = "\000image/png\000\003\000\x89PNG not really a picture"
let itunes = "\000eng" ^ "iTunNORM\000" ^ " 00000A2B 00000B3C"
let fixed n text = text ^ String.make (n - String.length text) '\000'

let version_1 ~title ~track ~genre =
  "TAG" ^ fixed 30 title ^ fixed 30 "Someone" ^ fixed 30 "Somewhere" ^ "1999"
  ^ fixed 28 "" ^ "\000"
  ^ String.make 1 (Char.chr track)
  ^ String.make 1 (Char.chr genre)

let with_file ?(extension = ".mp3") contents f =
  let path = Filename.temp_file "ditty" extension in
  Out_channel.with_open_bin path (fun oc -> output_string oc contents);
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () -> f path)

let contents path = In_channel.with_open_bin path In_channel.input_all

let has text data =
  let n = String.length text in
  let rec from i =
    i <= String.length data - n
    && (String.equal (String.sub data i n) text || from (i + 1))
  in
  from 0

let read path =
  match Tag.read path with
  | Ok (Some (file : Tag.file)) -> file
  | Ok None -> Alcotest.fail "not read as a format whose tags are written"
  | Error e -> Alcotest.fail (Tag.error_to_string e)

let write path t =
  match Tag.write path t with
  | Ok w -> w
  | Error e -> Alcotest.fail (Tag.error_to_string e)

let ends_with suffix data = String.ends_with ~suffix data

let an_untagged_song_is_tagged () =
  with_file sound (fun path ->
      Alcotest.check tags "none" Tag.empty (read path).tags;
      Alcotest.check written "moved" Sound_moved (write path some_tags);
      let file = read path in
      Alcotest.check tags "read back" some_tags file.tags;
      Alcotest.(check int) "its sound" (String.length sound) file.sound;
      let data = contents path in
      Alcotest.(check bool)
        "an ID3 2.3 tag" true
        (String.starts_with ~prefix:"ID3\003" data);
      Alcotest.(check bool) "the sound after it" true (ends_with sound data))

let a_tag_keeps_what_it_does_not_say () =
  let tag =
    id3 ~version:3 ~padding:600
      [
        frame ~version:3 "TIT2" (latin1 "Old title");
        frame ~version:3 "APIC" cover;
        frame ~version:3 "COMM" itunes;
        frame ~version:3 "COMM" ("\000eng\000" ^ "An old comment");
      ]
  in
  with_file (tag ^ sound) (fun path ->
      Alcotest.(check string) "read" "Old title" (read path).tags.title;
      Alcotest.(check string)
        "the comment without a description" "An old comment"
        (read path).tags.comment;
      Alcotest.check written "in place" In_place (write path some_tags);
      let data = contents path in
      Alcotest.(check int)
        "as long"
        (String.length (tag ^ sound))
        (String.length data);
      Alcotest.check tags "read back" some_tags (read path).tags;
      Alcotest.(check bool)
        "the cover" true
        (has (frame ~version:3 "APIC" cover) data);
      Alcotest.(check bool)
        "the player's comment" true
        (has (frame ~version:3 "COMM" itunes) data);
      Alcotest.(check bool) "no old comment" false (has "An old comment" data);
      Alcotest.(check bool) "the sound" true (ends_with sound data))

let a_version_4_tag_stays_one () =
  let tag =
    id3 ~version:4 ~padding:100
      [
        frame ~version:4 "TIT2" "\003Café";
        frame ~version:4 "TDRC" "\0032004-05-01";
      ]
  in
  with_file (tag ^ sound) (fun path ->
      let file = read path in
      Alcotest.(check string) "UTF-8" "Café" file.tags.title;
      Alcotest.(check string) "a date" "2004-05-01" file.tags.year;
      let changed = { file.tags with title = "Été" } in
      Alcotest.check written "in place" In_place (write path changed);
      Alcotest.(check char) "version 4" '\004' (contents path).[3];
      Alcotest.check tags "read back" changed (read path).tags)

let an_old_tag_is_read () =
  let tag =
    id3 ~version:2
      [
        frame ~version:2 "TT2" (latin1 "Paper lanterns");
        frame ~version:2 "TP1" (latin1 "Sente");
        frame ~version:2 "TCO" (latin1 "(17)");
        frame ~version:2 "PIC" "\000PNG\003\000\x89PNG a picture";
      ]
  in
  with_file (tag ^ sound) (fun path ->
      let file = read path in
      Alcotest.(check string) "title" "Paper lanterns" file.tags.title;
      Alcotest.(check string) "artist" "Sente" file.tags.artist;
      Alcotest.(check string) "a genre by its number" "Rock" file.tags.genre;
      Alcotest.(check bool)
        "moved" true
        (match write path some_tags with
        | Sound_moved -> true
        | In_place -> false);
      let data = contents path in
      Alcotest.(check bool)
        "now 2.3" true
        (String.starts_with ~prefix:"ID3\003" data);
      Alcotest.(check bool)
        "its picture, as one of 2.3" true
        (has "APIC" data && has "image/png\000\003\000\x89PNG a picture" data);
      Alcotest.check tags "read back" some_tags (read path).tags)

let version_1_says_the_same () =
  let ending = version_1 ~title:"Old" ~track:7 ~genre:17 in
  with_file (sound ^ ending) (fun path ->
      let file = read path in
      Alcotest.(check string) "title" "Old" file.tags.title;
      Alcotest.(check string) "track" "7" file.tags.track;
      Alcotest.(check string) "genre" "Rock" file.tags.genre;
      Alcotest.(check int) "its sound" (String.length sound) file.sound;
      let changed =
        { file.tags with title = "New"; track = "3"; genre = "Jazz" }
      in
      ignore (write path changed : Tag.written);
      let data = contents path in
      let tail = String.sub data (String.length data - 128) 128 in
      Alcotest.(check string)
        "its title" (fixed 30 "New") (String.sub tail 3 30);
      Alcotest.(check char) "its track" '\003' tail.[126];
      Alcotest.(check char) "its genre" '\008' tail.[127];
      Alcotest.(check bool)
        "the sound before it" true
        (ends_with (sound ^ tail) data);
      Alcotest.check tags "read back" changed (read path).tags)

let an_emptied_field_is_gone () =
  with_file sound (fun path ->
      ignore (write path some_tags : Tag.written);
      ignore (write path { some_tags with title = "" } : Tag.written);
      Alcotest.(check string) "no title" "" (read path).tags.title;
      Alcotest.(check bool) "no frame" false (has "TIT2" (contents path)))

let block ?(last = false) kind data =
  String.make 1 (Char.chr ((if last then 0x80 else 0) lor kind))
  ^ be24 (String.length data)
  ^ data

let comments ?(vendor = "reference libFLAC 1.4.3") entries =
  le32 (String.length vendor)
  ^ vendor
  ^ le32 (List.length entries)
  ^ String.concat "" (List.map (fun e -> le32 (String.length e) ^ e) entries)

let stream_info = String.make 34 '\001'

let flac_sound =
  "\xff\xf8\x69\x08" ^ String.init 2000 (fun i -> Char.chr (i mod 13))

let picture = "\000\000\000\003a flac picture"

let flac ?(padding = 0) entries =
  "fLaC" ^ block 0 stream_info ^ block 6 picture
  ^ block ~last:(padding = 0) 4 (comments entries)
  ^ (if padding = 0 then "" else block ~last:true 1 (String.make padding '\000'))
  ^ flac_sound

let a_flac_file_keeps_its_other_comments () =
  let entries =
    [ "TITLE=Old"; "REPLAYGAIN_TRACK_GAIN=-3.1 dB"; "tracknumber=4" ]
  in
  let before = flac ~padding:800 entries in
  with_file ~extension:".flac" before (fun path ->
      let file = read path in
      Alcotest.(check string) "title" "Old" file.tags.title;
      Alcotest.(check string) "any case" "4" file.tags.track;
      Alcotest.(check int) "its sound" (String.length flac_sound) file.sound;
      Alcotest.check written "in place" In_place (write path some_tags);
      let data = contents path in
      Alcotest.(check int) "as long" (String.length before) (String.length data);
      Alcotest.(check bool)
        "its stream first" true
        (String.starts_with ~prefix:("fLaC" ^ block 0 stream_info) data);
      Alcotest.(check bool)
        "its replay gain" true
        (has "REPLAYGAIN_TRACK_GAIN=-3.1 dB" data);
      Alcotest.(check bool) "its vendor" true (has "reference libFLAC" data);
      Alcotest.(check bool) "its picture" true (has (block 6 picture) data);
      Alcotest.(check bool) "no old track" false (has "tracknumber=4" data);
      Alcotest.(check bool) "its sound" true (ends_with flac_sound data);
      Alcotest.check tags "read back" some_tags (read path).tags)

let a_flac_file_grows () =
  with_file ~extension:".flac" (flac [ "TITLE=Old" ]) (fun path ->
      Alcotest.check written "moved" Sound_moved (write path some_tags);
      let data = contents path in
      Alcotest.(check bool) "its sound" true (ends_with flac_sound data);
      Alcotest.check tags "read back" some_tags (read path).tags;
      Alcotest.check written "room left" In_place
        (write path { some_tags with title = "A longer title than before" }))

let other_formats_are_not_written () =
  with_file ~extension:".ogg"
    ("OggS\000\002" ^ String.make 200 '\000')
    (fun path ->
      Alcotest.(check bool)
        "not read" true
        (match Tag.read path with
        | Ok None -> true
        | Ok (Some _) | Error _ -> false);
      Alcotest.(check bool)
        "not written" true
        (Result.is_error (Tag.write path some_tags)))

let a_damaged_tag_is_refused () =
  let tag =
    "ID3\003\000\000" ^ safe 100000 ^ frame ~version:3 "TIT2" (latin1 "x")
  in
  with_file (tag ^ sound) (fun path ->
      Alcotest.(check bool) "not read" true (Result.is_error (Tag.read path));
      Alcotest.(check bool)
        "not written" true
        (Result.is_error (Tag.write path some_tags));
      Alcotest.(check string) "untouched" (tag ^ sound) (contents path))

(* Text of any script, without the NUL that ends a tag's value. *)
let text =
  let uchar =
    QCheck.Gen.(
      map Uchar.of_int
        (oneof
           [
             int_range 1 0x7f; int_range 0x80 0xd7ff; int_range 0xe000 0x10ffff;
           ]))
  in
  let encode chars =
    let b = Buffer.create 16 in
    List.iter (Buffer.add_utf_8_uchar b) chars;
    Buffer.contents b
  in
  QCheck.make ~print:(Printf.sprintf "%S")
    QCheck.Gen.(map encode (list_size (int_range 0 40) uchar))

let comes_back ~extension ~start =
  QCheck.Test.make ~count:200
    ~name:(Printf.sprintf "any text comes back from a %s file" extension)
    (QCheck.pair text text) (fun (title, comment) ->
      let t = { some_tags with title; comment; artist = title } in
      with_file ~extension start (fun path ->
          ignore (write path t : Tag.written);
          Tag.equal t (read path).tags))

let () =
  Alcotest.run "tag"
    [
      ( "mp3",
        [
          Alcotest.test_case "an untagged song is tagged" `Quick
            an_untagged_song_is_tagged;
          Alcotest.test_case "a tag keeps what it does not say" `Quick
            a_tag_keeps_what_it_does_not_say;
          Alcotest.test_case "a version 2.4 tag stays one" `Quick
            a_version_4_tag_stays_one;
          Alcotest.test_case "an old tag is read" `Quick an_old_tag_is_read;
          Alcotest.test_case "version 1 says the same" `Quick
            version_1_says_the_same;
          Alcotest.test_case "an emptied field is gone" `Quick
            an_emptied_field_is_gone;
          Alcotest.test_case "a damaged tag is refused" `Quick
            a_damaged_tag_is_refused;
          QCheck_alcotest.to_alcotest
            (comes_back ~extension:".mp3" ~start:sound);
        ] );
      ( "flac",
        [
          Alcotest.test_case "a FLAC file keeps its other comments" `Quick
            a_flac_file_keeps_its_other_comments;
          Alcotest.test_case "a FLAC file grows" `Quick a_flac_file_grows;
          QCheck_alcotest.to_alcotest
            (comes_back ~extension:".flac" ~start:(flac [ "TITLE=Old" ]));
        ] );
      ( "others",
        [
          Alcotest.test_case "other formats are not written" `Quick
            other_formats_are_not_written;
        ] );
    ]

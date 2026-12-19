type t = {
  title : string;
  artist : string;
  album : string;
  year : string;
  track : string;
  genre : string;
  comment : string;
}

let empty =
  {
    title = "";
    artist = "";
    album = "";
    year = "";
    track = "";
    genre = "";
    comment = "";
  }

let equal a b =
  String.equal a.title b.title
  && String.equal a.artist b.artist
  && String.equal a.album b.album
  && String.equal a.year b.year
  && String.equal a.track b.track
  && String.equal a.genre b.genre
  && String.equal a.comment b.comment

type format = Mp3 | Flac
type file = { format : format; tags : t; sound : int }
type error = [ `Tag of string ]

let error_to_string (`Tag why) = why

type written = In_place | Sound_moved

let damaged = `Tag "Its tags are damaged, so Ditty leaves them as they are."
let ( let* ) = Result.bind
let need = function Some x -> Ok x | None -> Error damaged

let part data at length =
  if at < 0 || length < 0 || at > String.length data - length then None
  else Some (String.sub data at length)

let rest data at =
  Option.value (part data at (String.length data - at)) ~default:""

let byte data at =
  if at < 0 || at >= String.length data then None
  else Some (Char.code data.[at])

(* Big-endian, [bits] of each byte: ID3's synchsafe numbers have 7. *)
let number ?(bits = 8) data at length =
  Option.map
    (String.fold_left (fun n c -> (n lsl bits) lor Char.code c) 0)
    (part data at length)

let written_number ?(bits = 8) n length =
  String.init length (fun i ->
      Char.chr ((n lsr (bits * (length - 1 - i))) land ((1 lsl bits) - 1)))

let little data at =
  Option.map
    (fun four ->
      String.fold_right (fun c n -> (n lsl 8) lor Char.code c) four 0)
    (part data at 4)

let written_little n =
  String.init 4 (fun i -> Char.chr ((n lsr (8 * i)) land 0xff))

(* Text read from a file is made UTF-8 where it enters, a byte that is not
   becoming U+FFFD. *)
let decoded get data =
  let b = Buffer.create (String.length data) in
  let rec from at =
    if at < String.length data then (
      let d = get data at in
      Buffer.add_utf_8_uchar b (Uchar.utf_decode_uchar d);
      from (at + Uchar.utf_decode_length d))
  in
  from 0;
  Buffer.contents b

let of_latin_1 =
  decoded (fun data at ->
      Uchar.utf_decode 1 (Uchar.of_int (Char.code data.[at])))

let of_utf_8 = decoded String.get_utf_8_uchar

let fold_uchars f init text =
  let rec from at acc =
    if at >= String.length text then acc
    else
      let d = String.get_utf_8_uchar text at in
      from (at + Uchar.utf_decode_length d) (f acc (Uchar.utf_decode_uchar d))
  in
  from 0 init

let is_latin_1 = fold_uchars (fun fits u -> fits && Uchar.to_int u < 0x100) true

(* A character Latin-1 lacks is a question mark, as in ID3 version 1. *)
let to_latin_1 text =
  let b = Buffer.create (String.length text) in
  fold_uchars
    (fun () u ->
      let code = Uchar.to_int u in
      Buffer.add_char b (if code < 0x100 then Char.chr code else '?'))
    () text;
  Buffer.contents b

(* With the byte order mark ID3 version 2.3 asks of UTF-16. *)
let to_utf_16 text =
  let b = Buffer.create (2 * String.length text) in
  Buffer.add_string b "\xff\xfe";
  fold_uchars (fun () u -> Buffer.add_utf_16le_uchar b u) () text;
  Buffer.contents b

(* ID3 version 1's genres, by their numbers. *)
let genres =
  [|
    "Blues";
    "Classic Rock";
    "Country";
    "Dance";
    "Disco";
    "Funk";
    "Grunge";
    "Hip-Hop";
    "Jazz";
    "Metal";
    "New Age";
    "Oldies";
    "Other";
    "Pop";
    "R&B";
    "Rap";
    "Reggae";
    "Rock";
    "Techno";
    "Industrial";
    "Alternative";
    "Ska";
    "Death Metal";
    "Pranks";
    "Soundtrack";
    "Euro-Techno";
    "Ambient";
    "Trip-Hop";
    "Vocal";
    "Jazz+Funk";
    "Fusion";
    "Trance";
    "Classical";
    "Instrumental";
    "Acid";
    "House";
    "Game";
    "Sound Clip";
    "Gospel";
    "Noise";
    "Alternative Rock";
    "Bass";
    "Soul";
    "Punk";
    "Space";
    "Meditative";
    "Instrumental Pop";
    "Instrumental Rock";
    "Ethnic";
    "Gothic";
    "Darkwave";
    "Techno-Industrial";
    "Electronic";
    "Pop-Folk";
    "Eurodance";
    "Dream";
    "Southern Rock";
    "Comedy";
    "Cult";
    "Gangsta";
    "Top 40";
    "Christian Rap";
    "Pop/Funk";
    "Jungle";
    "Native American";
    "Cabaret";
    "New Wave";
    "Psychedelic";
    "Rave";
    "Showtunes";
    "Trailer";
    "Lo-Fi";
    "Tribal";
    "Acid Punk";
    "Acid Jazz";
    "Polka";
    "Retro";
    "Musical";
    "Rock & Roll";
    "Hard Rock";
  |]

let genre_numbered n =
  if n >= 0 && n < Array.length genres then Some genres.(n) else None

let digits text =
  (not (String.equal text ""))
  && String.for_all (fun c -> c >= '0' && c <= '9') text

let genre_of_number text =
  if digits text then Option.bind (int_of_string_opt text) genre_numbered
  else None

(* "(17)", "17" and "(17)Rock" all name rock. *)
let genre_of text =
  let named = Option.value (genre_of_number text) ~default:text in
  if not (String.starts_with ~prefix:"(" text) then named
  else
    match String.index_opt text ')' with
    | None -> text
    | Some close -> (
        match rest text (close + 1) with
        | "" ->
            Option.value
              (genre_of_number (String.sub text 1 (close - 1)))
              ~default:text
        | after -> after)

let genre_number genre =
  let rec find n =
    if n >= Array.length genres then 255
    else if
      String.equal
        (String.lowercase_ascii genres.(n))
        (String.lowercase_ascii genre)
    then n
    else find (n + 1)
  in
  find 0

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

  let wide encoding = encoding = 1 || encoding = 2

  (* Where a value written in an encoding ends: at a NUL, two in UTF-16. *)
  let value_end ~encoding data =
    if wide encoding then
      let rec at i =
        if i + 1 >= String.length data then None
        else if Char.equal data.[i] '\000' && Char.equal data.[i + 1] '\000'
        then Some (i, i + 2)
        else at (i + 2)
      in
      at 0
    else Option.map (fun i -> (i, i + 1)) (String.index_opt data '\000')

  let text_of ~encoding data =
    let first =
      match value_end ~encoding data with
      | Some (upto, _) -> String.sub data 0 upto
      | None -> data
    in
    match encoding with
    | 0 -> of_latin_1 first
    | 1 ->
        if String.starts_with ~prefix:"\xfe\xff" first then
          decoded String.get_utf_16be_uchar (rest first 2)
        else if String.starts_with ~prefix:"\xff\xfe" first then
          decoded String.get_utf_16le_uchar (rest first 2)
        else decoded String.get_utf_16le_uchar first
    | 2 -> decoded String.get_utf_16be_uchar first
    | _ -> of_utf_8 first

  let text data =
    match byte data 0 with
    | Some encoding -> text_of ~encoding (rest data 1)
    | None -> ""

  (* A comment's description and its text. *)
  let comment data =
    match byte data 0 with
    | None -> None
    | Some encoding ->
        let body = rest data 4 in
        Option.map
          (fun (upto, after) ->
            ( text_of ~encoding (String.sub body 0 upto),
              text_of ~encoding (rest body after) ))
          (value_end ~encoding body)

  type frame = {
    name : string;
    contents : string option;  (** None where compressed or encrypted. *)
    whole : string;  (** As it is written, its header too. *)
  }

  let readable ~version flags contents =
    let drop n data = rest data n in
    match version with
    | 3 ->
        if flags land 0xc0 <> 0 then None
        else Some (if flags land 0x20 <> 0 then drop 1 contents else contents)
    | 4 ->
        if flags land 0x0c <> 0 then None
        else
          let contents =
            if flags land 0x40 <> 0 then drop 1 contents else contents
          in
          let contents =
            if flags land 0x01 <> 0 then drop 4 contents else contents
          in
          Some (if flags land 0x02 <> 0 then restored contents else contents)
    | _ -> Some contents

  (* Up to the padding, or to a frame that runs past the tag. *)
  let frames ~version body =
    let header = if version = 2 then 6 else 10 in
    let rec from at found =
      match part body at header with
      | None -> List.rev found
      | Some head when Char.equal head.[0] '\000' -> List.rev found
      | Some head -> (
          let size =
            match version with
            | 2 -> number head 3 3
            | 3 -> number head 4 4
            | _ -> number ~bits:7 head 4 4
          in
          match Option.bind size (part body (at + header)) with
          | None -> List.rev found
          | Some contents ->
              let flags = if version = 2 then 0 else Char.code head.[9] in
              let frame =
                {
                  name = String.sub head 0 (if version = 2 then 3 else 4);
                  contents = readable ~version flags contents;
                  whole = head ^ contents;
                }
              in
              from (at + header + String.length contents) (frame :: found))
    in
    from 0 []

  type tag = {
    version : int;
    frames : frame list;
    length : int;  (** Its header and footer too. *)
  }

  let read data =
    if not (String.starts_with ~prefix:"ID3" data) then Ok None
    else
      let* version = need (byte data 3) in
      let* flags = need (byte data 5) in
      let* size = need (number ~bits:7 data 6 4) in
      let* () = if version >= 2 && version <= 4 then Ok () else Error damaged in
      let footer = if version = 4 && flags land 0x10 <> 0 then 10 else 0 in
      let* body = need (part data 10 size) in
      let* () =
        if 10 + size + footer <= String.length data then Ok ()
        else Error damaged
      in
      let body =
        if flags land 0x80 <> 0 && version < 4 then restored body else body
      in
      let* body =
        if flags land 0x40 = 0 then Ok (Some body)
        else
          match version with
          | 2 -> Ok None
          | 3 ->
              let* extended = need (number body 0 4) in
              Ok (Some (rest body (4 + extended)))
          | _ ->
              let* extended = need (number ~bits:7 body 0 4) in
              Ok (Some (rest body extended))
      in
      let frames =
        Option.fold body ~none:[] ~some:(fun body -> frames ~version body)
      in
      Ok (Some { version; frames; length = 10 + size + footer })

  let is_plain_comment frame =
    (String.equal frame.name "COMM" || String.equal frame.name "COM")
    && Option.fold (Option.bind frame.contents comment) ~none:false
         ~some:(fun (description, _) -> String.equal description "")

  let tags frames =
    let first names =
      Option.value ~default:""
        (List.find_map
           (fun frame ->
             if List.mem frame.name names then Option.map text frame.contents
             else None)
           frames)
    in
    {
      title = first [ "TIT2"; "TT2" ];
      artist = first [ "TPE1"; "TP1" ];
      album = first [ "TALB"; "TAL" ];
      year = first [ "TDRC"; "TYER"; "TYE" ];
      track = first [ "TRCK"; "TRK" ];
      genre = genre_of (first [ "TCON"; "TCO" ]);
      comment =
        Option.value ~default:""
          (List.find_map
             (fun frame ->
               if is_plain_comment frame then
                 Option.map snd (Option.bind frame.contents comment)
               else None)
             frames);
    }

  let frame ~version name contents =
    name
    ^ (if version = 4 then written_number ~bits:7 (String.length contents) 4
       else written_number (String.length contents) 4)
    ^ "\000\000" ^ contents

  (* UTF-8 in version 2.4; in 2.3 Latin-1 where it will do, else UTF-16. *)
  let encoded ~version text =
    if version = 4 then ("\003", text, "\000")
    else if is_latin_1 text then ("\000", to_latin_1 text, "\000")
    else ("\001", to_utf_16 text, "\000\000")

  let text_frame ~version name text =
    let encoding, text, _ = encoded ~version text in
    frame ~version name (encoding ^ text)

  let comment_frame ~version text =
    let encoding, text, ends = encoded ~version text in
    let description =
      if String.equal encoding "\001" then to_utf_16 "" else ""
    in
    frame ~version "COMM" (encoding ^ "eng" ^ description ^ ends ^ text)

  (* A picture of version 2.2 as one of 2.3, its format a MIME type. *)
  let picture (pic : frame) =
    Option.bind pic.contents (fun contents ->
        Option.map
          (fun format ->
            let mime =
              match String.uppercase_ascii format with
              | "JPG" -> "image/jpeg"
              | other -> "image/" ^ String.lowercase_ascii other
            in
            frame ~version:3 "APIC"
              (String.sub contents 0 1 ^ mime ^ "\000" ^ rest contents 4))
          (part contents 1 3))

  let ours = [ "TIT2"; "TPE1"; "TALB"; "TRCK"; "TCON"; "TYER"; "TDRC" ]

  let written ~version frames (t : t) =
    let kept =
      match version with
      | 2 ->
          List.filter_map
            (fun frame ->
              if String.equal frame.name "PIC" then picture frame else None)
            frames
      | _ ->
          List.filter_map
            (fun frame ->
              if List.mem frame.name ours || is_plain_comment frame then None
              else Some frame.whole)
            frames
    in
    let version = if version = 4 then 4 else 3 in
    let texts =
      List.filter_map
        (fun (name, text) ->
          if String.equal text "" then None
          else Some (text_frame ~version name text))
        [
          ("TIT2", t.title);
          ("TPE1", t.artist);
          ("TALB", t.album);
          ((if version = 4 then "TDRC" else "TYER"), t.year);
          ("TRCK", t.track);
          ("TCON", t.genre);
        ]
    in
    let comment =
      if String.equal t.comment "" then []
      else [ comment_frame ~version t.comment ]
    in
    (version, String.concat "" (kept @ texts @ comment))

  (* Of 128 bytes, at the end of the file. *)
  let version_1 data =
    match part data (String.length data - 128) 128 with
    | Some tail when String.starts_with ~prefix:"TAG" tail -> Some tail
    | Some _ | None -> None

  let of_version_1 tail =
    let field at width =
      let raw = String.sub tail at width in
      let raw =
        match String.index_opt raw '\000' with
        | Some upto -> String.sub raw 0 upto
        | None -> raw
      in
      of_latin_1 (String.trim raw)
    in
    let numbered =
      Char.equal tail.[125] '\000' && not (Char.equal tail.[126] '\000')
    in
    {
      title = field 3 30;
      artist = field 33 30;
      album = field 63 30;
      year = field 93 4;
      comment = field 97 (if numbered then 28 else 30);
      track = (if numbered then string_of_int (Char.code tail.[126]) else "");
      genre = Option.value (genre_numbered (Char.code tail.[127])) ~default:"";
    }

  let to_version_1 (t : t) =
    let fixed width text =
      let text = to_latin_1 text in
      if String.length text >= width then String.sub text 0 width
      else text ^ String.make (width - String.length text) '\000'
    in
    let number =
      let upto =
        Option.value
          (String.index_opt t.track '/')
          ~default:(String.length t.track)
      in
      match int_of_string_opt (String.sub t.track 0 upto) with
      | Some n when n > 0 && n < 256 && digits (String.sub t.track 0 upto) ->
          Some n
      | Some _ | None -> None
    in
    "TAG" ^ fixed 30 t.title ^ fixed 30 t.artist ^ fixed 30 t.album
    ^ fixed 4 t.year
    ^ (match number with
      | Some n -> fixed 28 t.comment ^ "\000" ^ String.make 1 (Char.chr n)
      | None -> fixed 30 t.comment)
    ^ String.make 1 (Char.chr (genre_number t.genre))

  (* Frames of MPEG sound, of layer I, II or III: AAC's have layer 0. *)
  let is_sound data at =
    match (byte data at, byte data (at + 1)) with
    | Some 0xff, Some b -> b land 0xe0 = 0xe0 && b land 0x06 <> 0
    | _ -> false
end

module Vorbis = struct
  type block = { kind : int; contents : string }

  let comments_kind = 4
  and padding_kind = 1

  (* Its blocks, and where its sound starts. *)
  let blocks data =
    let rec from at found =
      let* head = need (byte data at) in
      let* size = need (number data (at + 1) 3) in
      let* contents = need (part data (at + 4) size) in
      let found = { kind = head land 0x7f; contents } :: found in
      if head land 0x80 <> 0 then Ok (List.rev found, at + 4 + size)
      else from (at + 4 + size) found
    in
    from 4 []

  (* Who wrote them, and each as it is written, "NAME=value". *)
  let comments contents =
    let* vendor_length = need (little contents 0) in
    let* vendor = need (part contents 4 vendor_length) in
    let* count = need (little contents (4 + vendor_length)) in
    let rec entries at n found =
      if n = 0 then Ok (List.rev found)
      else
        let* length = need (little contents at) in
        let* entry = need (part contents (at + 4) length) in
        entries (at + 4 + length) (n - 1) (entry :: found)
    in
    let* entries = entries (8 + vendor_length) count [] in
    Ok (vendor, entries)

  let name entry =
    String.uppercase_ascii
      (match String.index_opt entry '=' with
      | Some upto -> String.sub entry 0 upto
      | None -> entry)

  let value entry =
    match String.index_opt entry '=' with
    | Some upto -> of_utf_8 (rest entry (upto + 1))
    | None -> ""

  let tags entries =
    let first names =
      Option.value ~default:""
        (List.find_map
           (fun entry ->
             if List.mem (name entry) names then Some (value entry) else None)
           entries)
    in
    {
      title = first [ "TITLE" ];
      artist = first [ "ARTIST" ];
      album = first [ "ALBUM" ];
      year = first [ "DATE"; "YEAR" ];
      track = first [ "TRACKNUMBER" ];
      genre = first [ "GENRE" ];
      comment = first [ "COMMENT"; "DESCRIPTION" ];
    }

  let ours =
    [
      "TITLE";
      "ARTIST";
      "ALBUM";
      "DATE";
      "YEAR";
      "TRACKNUMBER";
      "GENRE";
      "COMMENT";
      "DESCRIPTION";
    ]

  let written ~vendor entries (t : t) =
    let kept =
      List.filter (fun entry -> not (List.mem (name entry) ours)) entries
    in
    let added =
      List.filter_map
        (fun (name, text) ->
          if String.equal text "" then None else Some (name ^ "=" ^ text))
        [
          ("TITLE", t.title);
          ("ARTIST", t.artist);
          ("ALBUM", t.album);
          ("DATE", t.year);
          ("TRACKNUMBER", t.track);
          ("GENRE", t.genre);
          ("COMMENT", t.comment);
        ]
    in
    let all = kept @ added in
    written_little (String.length vendor)
    ^ vendor
    ^ written_little (List.length all)
    ^ String.concat ""
        (List.map
           (fun entry -> written_little (String.length entry) ^ entry)
           all)
end

(* What tags are written as: the bytes before the sound, which replace so many
   there were, and at the end an ID3 version 1 tag in place of the one there
   was. The bytes are never fewer than they replace. *)
type rewrite = { head : string; replacing : int; ending : string option }

(* Room left for tags to grow into: as much as the reference encoders leave. *)
let id3_room = 1024
and flac_room = 8192

let mp3_rewrite data (tag : Id3.tag option) (t : t) =
  let version, frames =
    Option.fold tag ~none:(3, []) ~some:(fun (tag : Id3.tag) ->
        (tag.version, tag.frames))
  in
  let version, body = Id3.written ~version frames t in
  let replacing =
    Option.fold tag ~none:0 ~some:(fun (tag : Id3.tag) -> tag.length)
  in
  let room = replacing - 10 in
  let size =
    if String.length body <= room then room else String.length body + id3_room
  in
  if size >= 1 lsl 28 then Error (`Tag "Its tags are too large to write.")
  else
    Ok
      {
        head =
          "ID3"
          ^ String.make 1 (Char.chr version)
          ^ "\000\000"
          ^ written_number ~bits:7 size 4
          ^ body
          ^ String.make (size - String.length body) '\000';
        replacing;
        ending = Option.map (fun _ -> Id3.to_version_1 t) (Id3.version_1 data);
      }

let flac_rewrite data (t : t) =
  let* blocks, sound = Vorbis.blocks data in
  let* vendor, entries =
    match
      List.find_opt
        (fun (b : Vorbis.block) -> b.kind = Vorbis.comments_kind)
        blocks
    with
    | Some b -> Vorbis.comments b.contents
    | None -> Ok ("Ditty", [])
  in
  let* info, others =
    match
      List.filter
        (fun (b : Vorbis.block) ->
          b.kind <> Vorbis.comments_kind && b.kind <> Vorbis.padding_kind)
        blocks
    with
    | ({ kind = 0; _ } as info) :: others -> Ok (info, others)
    | _ -> Error damaged
  in
  let comments : Vorbis.block =
    { kind = Vorbis.comments_kind; contents = Vorbis.written ~vendor entries t }
  in
  let kept = (info :: comments :: others : Vorbis.block list) in
  let length =
    List.fold_left
      (fun n (b : Vorbis.block) -> n + 4 + String.length b.contents)
      0 kept
  in
  let room = sound - 4 in
  let padding =
    if length = room then None
    else if length + 4 <= room then Some (room - length - 4)
    else Some flac_room
  in
  let all =
    kept
    @ Option.fold padding ~none:[] ~some:(fun n ->
        [
          { Vorbis.kind = Vorbis.padding_kind; contents = String.make n '\000' };
        ])
  in
  if
    List.exists
      (fun (b : Vorbis.block) -> String.length b.contents >= 1 lsl 24)
      all
  then Error (`Tag "Its tags are too large to write.")
  else
    let last = List.length all - 1 in
    Ok
      {
        head =
          "fLaC"
          ^ String.concat ""
              (List.mapi
                 (fun i (b : Vorbis.block) ->
                   String.make 1
                     (Char.chr ((if i = last then 0x80 else 0) lor b.kind))
                   ^ written_number (String.length b.contents) 3
                   ^ b.contents)
                 all);
        replacing = sound;
        ending = None;
      }

let contents path =
  match In_channel.with_open_bin path In_channel.input_all with
  | data -> Ok data
  | exception Sys_error why -> Error (`Tag why)

type parsed =
  | Mp3_file of { tag : Id3.tag option; sound : int; tags : t }
  | Flac_file of { sound : int; tags : t }
  | Other

let parse path data =
  if String.starts_with ~prefix:"fLaC" data then
    let* blocks, sound = Vorbis.blocks data in
    let* tags =
      match
        List.find_opt
          (fun (b : Vorbis.block) -> b.kind = Vorbis.comments_kind)
          blocks
      with
      | Some b ->
          let* _vendor, entries = Vorbis.comments b.contents in
          Ok (Vorbis.tags entries)
      | None -> Ok empty
    in
    Ok (Flac_file { sound = String.length data - sound; tags })
  else
    let* tag = Id3.read data in
    let start =
      Option.fold tag ~none:0 ~some:(fun (tag : Id3.tag) -> tag.length)
    in
    let ending = Id3.version_1 data in
    let is_mp3 =
      Option.is_some tag || Option.is_some ending || Id3.is_sound data start
      || String.equal (String.lowercase_ascii (Filename.extension path)) ".mp3"
    in
    let flac_behind =
      String.equal (Option.value (part data start 4) ~default:"") "fLaC"
    in
    if (not is_mp3) || flac_behind then Ok Other
    else
      let of_2 =
        Option.fold tag ~none:empty ~some:(fun (tag : Id3.tag) ->
            Id3.tags tag.frames)
      in
      let of_1 = Option.fold ending ~none:empty ~some:Id3.of_version_1 in
      let either a b = if String.equal a "" then b else a in
      let tags =
        {
          title = either of_2.title of_1.title;
          artist = either of_2.artist of_1.artist;
          album = either of_2.album of_1.album;
          year = either of_2.year of_1.year;
          track = either of_2.track of_1.track;
          genre = either of_2.genre of_1.genre;
          comment = either of_2.comment of_1.comment;
        }
      in
      let sound =
        String.length data - start
        - Option.fold ending ~none:0 ~some:String.length
      in
      Ok (Mp3_file { tag; sound; tags })

let read path =
  let* data = contents path in
  let* parsed = parse path data in
  Ok
    (match parsed with
    | Mp3_file { sound; tags; _ } -> Some { format = Mp3; tags; sound }
    | Flac_file { sound; tags } -> Some { format = Flac; tags; sound }
    | Other -> None)

(* Heard here, as one that only its closing refuses would not be. *)
let write_at path pieces =
  match
    Out_channel.with_open_gen [ Open_wronly; Open_binary ] 0o644 path (fun oc ->
        List.iter
          (fun (at, bytes) ->
            Out_channel.seek oc (Int64.of_int at);
            Out_channel.output_string oc bytes)
          pieces;
        Out_channel.flush oc)
  with
  | () -> Ok ()
  | exception Sys_error why -> Error (`Tag why)

let write path t =
  let* data = contents path in
  let* parsed = parse path data in
  let* rewrite =
    match parsed with
    | Mp3_file { tag; _ } -> mp3_rewrite data tag t
    | Flac_file _ -> flac_rewrite data t
    | Other -> Error (`Tag "Ditty writes the tags of MP3 and FLAC files alone.")
  in
  let { head; replacing; ending } = rewrite in
  let length = String.length data in
  let ending_length = Option.fold ending ~none:0 ~some:String.length in
  if String.length head = replacing then
    let* () =
      write_at path
        ((0, head)
        :: Option.fold ending ~none:[] ~some:(fun e -> [ (length - 128, e) ]))
    in
    Ok In_place
  else
    let sound =
      String.sub data replacing (length - replacing - ending_length)
    in
    let moved = head ^ sound ^ Option.value ending ~default:"" in
    (* What is past the song's end first: a disk with no room for it leaves the
       song as it was, and the rest takes no more. *)
    let past = String.sub moved length (String.length moved - length) in
    match write_at path [ (length, past) ] with
    | Error _ as e ->
        (match Unix.truncate path length with
        | () -> ()
        | exception Unix.Unix_error _ -> ());
        e
    | Ok () ->
        let* () = write_at path [ (0, String.sub moved 0 length) ] in
        Ok Sound_moved

type t = { skip : int; count : int option }

let whole = { skip = 0; count = None }
let byte data at = if at < String.length data then Char.code data.[at] else 0

let be32 data at =
  if at + 4 > String.length data then 0
  else Int32.to_int (String.get_int32_be data at) land 0xffffffff

let is data at text =
  at + String.length text <= String.length data
  && String.equal (String.sub data at (String.length text)) text

let rec find data text at =
  if at + String.length text > String.length data then None
  else if is data at text then Some at
  else find data text (at + 1)

let rec find_last data text at =
  if at < 0 then None
  else if is data at text then Some at
  else find_last data text (at - 1)

(* A decoder is this late, whatever the encoder was. *)
let mp3_decoder = 529

(* LAME's header, in the first frame where the sound would be: its place there,
   whether it counts frames, and then bytes, a table and a quality, each when
   its flag is set. *)
let of_mp3 data =
  let newest = byte data 1 land 0x08 <> 0 in
  let mono = byte data 3 lsr 6 = 3 in
  let at =
    match (newest, mono) with
    | true, false -> 36
    | true, true | false, false -> 21
    | false, true -> 13
  in
  let flags = be32 data (at + 4) in
  let has flag size = if flags land flag <> 0 then size else 0 in
  if
    byte data 0 <> 0xff
    || (not (is data at "Xing" || is data at "Info"))
    || flags land 1 = 0
  then whole
  else
    let lame = at + 8 + has 1 4 + has 2 4 + has 4 100 + has 8 4 in
    let delay =
      (byte data (lame + 21) lsl 4) lor (byte data (lame + 22) lsr 4)
    in
    let padding =
      ((byte data (lame + 22) land 0x0f) lsl 8) lor byte data (lame + 23)
    in
    let frames = be32 data (at + 8) in
    let count = (frames * if newest then 1152 else 576) - delay - padding in
    if
      (not (is data lame "LAME" || is data lame "Lavc" || is data lame "Lavf"))
      || count <= 0
    then whole
    else { skip = delay + mp3_decoder; count = Some count }

(* iTunes says it in text. An edit list says it too, which the Media Kit's
   decoder heeds. *)
let of_mp4 data =
  match (find data "elst" 0, find data "iTunSMPB" 0) with
  | None, Some at -> (
      match Option.map (fun at -> at + 13) (find data "data" at) with
      | Some text when text + 36 <= String.length data -> (
          match
            List.filter
              (fun word -> not (String.equal word ""))
              (String.split_on_char ' '
                 (String.sub data text (Int.min 60 (String.length data - text))))
            |> List.map (fun word -> int_of_string_opt ("0x" ^ word))
          with
          | Some _ :: Some skip :: Some _ :: Some count :: _ when count > 0 ->
              { skip; count = Some count }
          | _ -> whole)
      | Some _ | None -> whole)
  | Some _, _ | None, None -> whole

(* The last page says how many samples there are up to its end. *)
let of_ogg ~start ~ending =
  match find_last ending "OggS" (String.length ending - 14) with
  | None -> whole
  | Some page ->
      let until = Int64.to_int (String.get_int64_le ending (page + 6)) in
      let before =
        match find start "OpusHead" 0 with
        | Some at when at + 12 <= String.length start ->
            String.get_uint16_le start (at + 10)
        | Some _ | None -> 0
      in
      if until > before then { skip = 0; count = Some (until - before) }
      else whole

let chunk = 64 * 1024

(* Where an MP4 says it is a part of a file that may be at its end. *)
let mp4_most = 4 * 1024 * 1024

let read path =
  let part file ~from most =
    let length = Int64.to_int (In_channel.length file) in
    let from = Int.max 0 (Int.min from length) in
    In_channel.seek file (Int64.of_int from);
    Option.value
      (In_channel.really_input_string file (Int.min most (length - from)))
      ~default:""
  in
  let from_start file = part file ~from:0 in
  let from_end file most =
    part file ~from:(Int64.to_int (In_channel.length file) - most) most
  in
  match
    In_channel.with_open_bin path (fun file ->
        match String.lowercase_ascii (Filename.extension path) with
        | ".mp3" ->
            let tag = from_start file 10 in
            let size =
              List.fold_left
                (fun size at -> (size lsl 7) lor (byte tag at land 0x7f))
                0 [ 6; 7; 8; 9 ]
            in
            of_mp3
              (part file ~from:(if is tag 0 "ID3" then size + 10 else 0) 1024)
        | ".m4a" | ".mp4" | ".aac" -> (
            match of_mp4 (from_start file mp4_most) with
            | { skip = 0; count = None } -> of_mp4 (from_end file mp4_most)
            | found -> found)
        | ".ogg" | ".oga" | ".opus" ->
            of_ogg ~start:(from_start file chunk) ~ending:(from_end file chunk)
        | _ -> whole)
  with
  | exception Sys_error _ -> whole
  | found -> found

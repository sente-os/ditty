(* Where the comment header's text starts, by what goes before it. *)
let start data =
  let find marker =
    let last = String.length data - String.length marker in
    let rec at i =
      if i > last then None
      else if String.equal (String.sub data i (String.length marker)) marker
      then Some (i + String.length marker)
      else at (i + 1)
    in
    at 0
  in
  match find "\003vorbis" with Some _ as i -> i | None -> find "OpusTags"

let length data at =
  if at + 4 > String.length data then None
  else
    let n = Int32.to_int (String.get_int32_le data at) in
    if n < 0 then None else Some n

let text data at =
  Option.bind (length data at) (fun n ->
      if n > String.length data - at - 4 then None
      else Some (String.sub data (at + 4) n, at + 4 + n))

let tag entry =
  Option.map
    (fun i ->
      ( String.uppercase_ascii (String.sub entry 0 i),
        String.sub entry (i + 1) (String.length entry - i - 1) ))
    (String.index_opt entry '=')

let read data =
  let rec entries at left tags =
    if left = 0 then tags
    else
      match text data at with
      | None -> tags
      | Some (entry, next) ->
          entries next (left - 1) (Option.to_list (tag entry) @ tags)
  in
  match Option.bind (start data) (text data) with
  | None -> []
  | Some (_encoder, at) -> (
      match length data at with
      | None -> []
      | Some count -> List.rev (entries (at + 4) count []))

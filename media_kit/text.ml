(* What a server wrote, in UTF-8 or in Latin-1, which most that do not write
   the one write. *)
let utf_8 text =
  if String.is_valid_utf_8 text then text
  else
    let b = Buffer.create (String.length text * 2) in
    String.iter (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_char c)) text;
    Buffer.contents b

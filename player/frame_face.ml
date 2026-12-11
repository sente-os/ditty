module Canvas = Guitype.Pixel_canvas
module Picture = Guitype.Picture

type control = Close | Full | Inside

(* Winamp 2's own numbers, for the windows gen.bmp frames. *)
let top = 20
let bottom = 14
let left = 11
let right = 8
let tile = 25
let corner = 125
let corner_wide = 20
let least = (275, 116)

let inside ~width ~height : Canvas.box =
  {
    x = left;
    y = top;
    width = width - left - right;
    height = height - top - bottom;
  }

let title_bar ~width : Canvas.box =
  { x = 0; y = 0; width = width - 22; height = 14 }

let grip ~width ~height : Canvas.box =
  {
    x = width - corner_wide;
    y = height - corner_wide;
    width = corner_wide;
    height = corner_wide;
  }

let control_at skin ~width ~height ~x ~y =
  let within (left, top, wide, high) =
    x >= left && x < left + wide && y >= top && y < top + high
  in
  if within (width - 11, 3, 9, 9) then Some Close
  else if within (width - 21, 3, 9, 9) then
    if Option.is_none (Skin.frame skin) then Some Full else None
  else
    let { x; y; width; height } : Canvas.box = inside ~width ~height in
    if within (x, y, width, height) then Some Inside else None

let piece picture (x, y) (width, height) (at_x, at_y) =
  Canvas.Piece { picture; from = { x; y; width; height }; x = at_x; y = at_y }

(* What [from] holds, again and again to fill [box]. *)
let tiled picture from (wide, high) (box : Canvas.box) =
  let along whole step f =
    List.concat
      (List.init
         ((whole + step - 1) / step)
         (fun i -> f (i * step) (Int.min step (whole - (i * step)))))
  in
  along box.width wide (fun x width ->
      along box.height high (fun y height ->
          [ piece picture from (width, height) (box.x + x, box.y + y) ]))

(* Where the letters of gen.bmp are: each ends where the colour around them
   comes back. *)
let letters_top = 88
let letter_height = 7

let letters (picture : Picture.t) =
  let pixel x =
    String.get_int32_le picture.pixels (((letters_top * picture.width) + x) * 4)
  in
  let around = pixel 0 in
  let rec from x letter found =
    if letter > 'Z' then found
    else
      let rec past x =
        if x >= picture.width || Int32.equal (pixel x) around then x
        else past (x + 1)
      in
      let next = past x in
      from (next + 1)
        (Char.chr (Char.code letter + 1))
        ((letter, (x, next - x)) :: found)
  in
  if picture.height < letters_top + letter_height then [] else from 1 'A' []

let space = 5

let lettered picture title =
  let letters = letters picture in
  let place x c =
    match List.assoc_opt c letters with
    | Some (from, width) -> (x + width, Some (from, width, x))
    | None -> (x + space, None)
  in
  let width, placed =
    List.fold_left_map place 0
      (List.of_seq (String.to_seq (String.uppercase_ascii title)))
  in
  let write ~x =
    List.map
      (fun (from, width, along) ->
        piece picture (from, letters_top) (width, letter_height) (x + along, 4))
      (List.filter_map Fun.id placed)
  in
  (width, write)

let sides picture ~left_at ~right_at ~width ~height =
  let high = height - top - bottom in
  tiled picture left_at (left, 29)
    { x = 0; y = top; width = left; height = high }
  @ tiled picture right_at (right, 29)
      { x = width - right; y = top; width = right; height = high }

let draw_framed picture ~title ~width ~height =
  let text_width, write = lettered picture title in
  let middle = Int.min (width - (4 * tile)) (text_width + 6) in
  let middle_at = (width - middle) / 2 in
  let across x width from =
    tiled picture from (tile, top) { x; y = 0; width; height = top }
  in
  let foot = height - bottom in
  List.concat
    [
      across tile (middle_at - (2 * tile)) (104, 0);
      across
        (middle_at + middle + tile)
        (width - middle_at - middle - (2 * tile))
        (104, 0);
      across middle_at middle (52, 0);
      [
        piece picture (0, 0) (tile, top) (0, 0);
        piece picture (26, 0) (tile, top) (middle_at - tile, 0);
        piece picture (78, 0) (tile, top) (middle_at + middle, 0);
        piece picture (130, 0) (tile, top) (width - tile, 0);
      ];
      write ~x:(middle_at + ((middle - text_width) / 2));
      sides picture ~left_at:(127, 42) ~right_at:(139, 42) ~width ~height;
      tiled picture (127, 72) (tile, bottom)
        { x = corner; y = foot; width = width - (2 * corner); height = bottom };
      [
        piece picture (0, 42) (corner, bottom) (0, foot);
        piece picture (0, 57) (corner, bottom) (width - corner, foot);
      ];
    ]

(* A skin that frames no such windows frames its playlist: that one's edges,
   clear of its buttons and its name. *)
let draw_as_playlist skin ~width ~height =
  let picture = Skin.picture skin Playlist in
  let foot = height - bottom and foot_from = 110 - bottom in
  List.concat
    [
      tiled picture (127, 0) (tile, top) { x = 0; y = 0; width; height = top };
      [
        piece picture (0, 0) (tile, top) (0, 0);
        piece picture (153, 0) (tile, top) (width - tile, 0);
      ];
      sides picture ~left_at:(0, 42) ~right_at:(43, 42) ~width ~height;
      tiled picture
        (179, 38 - bottom)
        (tile, bottom)
        {
          x = left;
          y = foot;
          width = width - left - corner_wide;
          height = bottom;
        };
      [
        piece picture (0, foot_from) (left, bottom) (0, foot);
        piece picture
          (276 - corner_wide, foot_from)
          (corner_wide, bottom)
          (width - corner_wide, foot);
      ];
    ]

let draw skin ~title ~width ~height =
  match Skin.frame skin with
  | Some picture -> draw_framed picture ~title ~width ~height
  | None -> draw_as_playlist skin ~width ~height

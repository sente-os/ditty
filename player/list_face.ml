module Canvas = Guitype.Pixel_canvas

type control =
  | Close
  | Shade
  | Add
  | Remove
  | Select
  | Arrange
  | List_file
  | Transport of Face.control
  | Scroll
  | Size
  | Row of int

(* Winamp 2's own numbers. *)
let least_width = Face.width
let step = 25
let top = 20
let bottom = 38
let side = 29
let row_height = 13
let left = 12
let right ~width = width - 20
let thumb_height = 18

let height_of ~rows =
  let sides = ((rows * row_height) + side - 1) / side in
  top + bottom + (side * Int.max 2 sides)

let width_of wide =
  least_width + (step * Int.max 0 ((wide - least_width + (step / 2)) / step))

let beside_two = 2 * Face.height ~shaded:false
let rows ~height = (height - top - bottom) / row_height

let title_bar ~width : Canvas.box =
  { x = 0; y = 0; width = width - 22; height = 14 }

let transport : Face.control list = [ Previous; Play; Pause; Stop; Next; Open ]

let within x y (left, top, width, height) =
  x >= left && x < left + width && y >= top && y < top + height

let strip_control_at ~width ~x ~y =
  if within x y (width - 11, 3, 9, 9) then Some Close
  else if within x y (width - 21, 3, 9, 9) then Some Shade
  else None

let control_at ~width ~height ~x ~y =
  let right = right ~width in
  let foot = height - 30 in
  let is = within x y in
  if Option.is_some (strip_control_at ~width ~x ~y) then
    strip_control_at ~width ~x ~y
  else if is (14, foot, 22, 18) then Some Add
  else if is (43, foot, 22, 18) then Some Remove
  else if is (72, foot, 22, 18) then Some Select
  else if is (101, foot, 22, 18) then Some Arrange
  else if is (width - 44, foot, 22, 18) then Some List_file
  else if is (width - 147, height - 16, 60, 10) then
    Option.map
      (fun control -> Transport control)
      (List.nth_opt transport ((x - (width - 147)) / 10))
  else if is (width - 20, height - 20, 20, 20) then Some Size
  else if is (right, top, 20, height - top - bottom) then Some Scroll
  else if is (left, top, right - left, rows ~height * row_height) then
    Some (Row ((y - top) / row_height))
  else None

let row_at ~height ~y =
  let row = (y - top) / row_height in
  Int.max 0 (Int.min (rows ~height - 1) row)

let past ~height ~y =
  if y < top then -1
  else if y >= top + (rows ~height * row_height) then 1
  else 0

let run ~height = height - top - bottom - thumb_height

let first_at ~height ~length ~y =
  let last = Int.max 0 (length - rows ~height) in
  let run = run ~height in
  let along = Int.max 0 (Int.min run (y - top - (thumb_height / 2))) in
  ((along * last) + (run / 2)) / run

let time s = Printf.sprintf "%d:%02d" (s / 60) (s mod 60)

let draw skin playlist ~elapsed ~width ~height ~first =
  let right = right ~width in
  let piece (x, y) (width, height) (at_x, at_y) =
    Canvas.Piece
      {
        picture = Skin.picture skin Playlist;
        from = { x; y; width; height };
        x = at_x;
        y = at_y;
      }
  in
  let colors = Skin.colors skin in
  let across =
    List.init
      ((width - 50) / step)
      (fun i -> piece (127, 0) (step, 20) (25 + (i * step), 0))
  in
  let sides =
    List.concat
      (List.init
         ((height - top - bottom) / side)
         (fun i ->
           let y = top + (i * side) in
           [
             piece (0, 42) (12, 29) (0, y);
             piece (31, 42) (20, 29) (width - 20, y);
           ]))
  in
  let back =
    Canvas.Fill
      ( colors.background,
        {
          x = left;
          y = top;
          width = right - left;
          height = height - top - bottom;
        } )
  in
  let row i =
    let place = first + i in
    match Playlist.song playlist place with
    | None -> []
    | Some song ->
        let y = top + (i * row_height) in
        let color =
          if Option.equal Int.equal (Playlist.current playlist) (Some place)
          then colors.current
          else colors.normal
        in
        let time = Option.map time song.seconds in
        let room = right - left - 6 in
        List.concat
          [
            (if Playlist.is_selected playlist place then
               [
                 Canvas.Fill
                   ( colors.selected,
                     { x = left; y; width = right - left; height = row_height }
                   );
               ]
             else []);
            [
              Canvas.Write
                {
                  text = Printf.sprintf "%d. %s" (place + 1) song.title;
                  color;
                  x = left + 2;
                  y = y + 10;
                  width = room - 32;
                  right = false;
                };
            ];
            List.map
              (fun text ->
                Canvas.Write
                  {
                    text;
                    color;
                    x = right - 3;
                    y = y + 10;
                    width = 40;
                    right = true;
                  })
              (Option.to_list time);
          ]
  in
  let last = Int.max 0 (Playlist.length playlist - rows ~height) in
  let thumb = if last = 0 then 0 else Int.min last first * run ~height / last in
  List.concat
    [
      [ back ];
      List.concat (List.init (rows ~height) row);
      across;
      [
        piece (0, 0) (25, 20) (0, 0);
        piece (26, 0) (100, 20) ((width - 100) / 2, 0);
        piece (153, 0) (25, 20) (width - 25, 0);
      ];
      sides;
      List.init
        ((width - least_width) / step)
        (fun i -> piece (179, 0) (step, 38) (125 + (i * step), height - bottom));
      [
        piece (0, 72) (125, 38) (0, height - bottom);
        piece (126, 72) (150, 38) (width - 150, height - bottom);
        piece (52, 53) (8, 18) (width - 15, top + thumb);
      ];
      Face.write skin ~room:90
        (time (Playlist.total_selected playlist)
        ^ "/"
        ^ time (Playlist.total playlist))
        ~x:(width - 142) ~y:(height - 27);
      (match elapsed with
      | Some seconds ->
          Face.write skin ~room:30
            (Printf.sprintf "%5s" (time seconds))
            ~x:(width - 84) ~y:(height - 15)
      | None -> []);
    ]

(* Between the strip's left edge and its buttons. *)
let strip_left = 5
let strip_right ~width = width - 32

let draw_strip skin playlist ~width =
  let piece (x, y) wide at_x =
    Canvas.Piece
      {
        picture = Skin.picture skin Playlist;
        from = { x; y; width = wide; height = 14 };
        x = at_x;
        y = 0;
      }
  in
  let text =
    match Playlist.current playlist with
    | None -> []
    | Some place -> (
        match Playlist.song playlist place with
        | None -> []
        | Some song ->
            let wide t = Face.text_width t in
            let time = Option.fold ~none:"" ~some:time song.seconds in
            let time_left = strip_right ~width - wide time in
            Face.write skin time ~x:time_left ~y:4
            @ Face.write skin
                ~room:(time_left - strip_left - wide " ")
                (Printf.sprintf "%d. %s" (place + 1) song.title)
                ~x:strip_left ~y:4)
  in
  piece (72, 42) 25 0
  :: List.init
       ((width - 75) / step)
       (fun i -> piece (72, 57) step (25 + (i * step)))
  @ (piece (99, 42) 50 (width - 50) :: text)

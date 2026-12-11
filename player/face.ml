module Pixel_canvas = Guitype.Pixel_canvas

(* Where everything is, Winamp 2's own numbers, which every skin is made to. *)
let width = 275
let whole_height = 116
let strip_height = 14
let height ~shaded = if shaded then strip_height else whole_height

type control =
  | Menu
  | Minimize
  | Shade
  | Close
  | Previous
  | Play
  | Pause
  | Stop
  | Next
  | Open
  | Shuffle
  | Repeat
  | Volume
  | Balance
  | Position
  | Equalizer
  | Playlist
  | Visualiser
  | Double_size
  | Time
  | Visual

(* Every constructor is constant, so identity is equality. *)
let equal (a : control) (b : control) = a == b

type status = Stopped | Playing | Paused
type heard = Bars of Spectrum.t | Wave of float array

type shown = {
  shaded : bool;
  status : status;
  title : string;
  scroll : int;
  time : int option;
  position : float option;
  volume : float;
  balance : float;
  kbps : int option;
  khz : int option;
  stereo : bool option;
  shuffle : bool;
  repeat : bool;
  equalizer : bool;
  playlist : bool;
  heard : heard option;
  pressed : control option;
}

let box x y width height : Pixel_canvas.box = { x; y; width; height }
let title_bar ~shaded = box 16 0 (if shaded then 151 else 227) strip_height

let place = function
  | Menu -> box 6 3 9 9
  | Minimize -> box 244 3 9 9
  | Shade -> box 254 3 9 9
  | Close -> box 264 3 9 9
  | Previous -> box 16 88 23 18
  | Play -> box 39 88 23 18
  | Pause -> box 62 88 23 18
  | Stop -> box 85 88 23 18
  | Next -> box 108 88 22 18
  | Open -> box 136 89 22 16
  | Shuffle -> box 164 89 47 15
  | Repeat -> box 211 89 28 15
  | Volume -> box 107 57 68 13
  | Balance -> box 177 57 38 13
  | Position -> box 16 72 248 10
  | Equalizer -> box 219 58 23 12
  | Playlist -> box 242 58 23 12
  | Visualiser -> box 10 55 8 7
  | Double_size -> box 10 47 8 8
  | Time -> box 36 26 63 13
  | Visual -> box 24 43 76 16

let controls =
  [
    Menu;
    Minimize;
    Shade;
    Close;
    Previous;
    Play;
    Pause;
    Stop;
    Next;
    Open;
    Shuffle;
    Repeat;
    Volume;
    Balance;
    Position;
    Equalizer;
    Playlist;
    Visualiser;
    Double_size;
    Time;
    Visual;
  ]

(* The strip's, of those it has. *)
let strip_place = function
  | (Menu | Minimize | Shade | Close) as control -> Some (place control)
  | Previous -> Some (box 169 4 8 7)
  | Play -> Some (box 177 4 10 7)
  | Pause -> Some (box 187 4 10 7)
  | Stop -> Some (box 197 4 9 7)
  | Next -> Some (box 206 4 8 7)
  | Open -> Some (box 216 4 9 7)
  | Position -> Some (box 226 4 17 7)
  | Time -> Some (box 128 3 29 8)
  | Visual -> Some (box 79 5 38 5)
  | Shuffle | Repeat | Volume | Balance | Equalizer | Playlist | Visualiser
  | Double_size ->
      None

let place_on ~shaded control =
  if shaded then strip_place control else Some (place control)

let control_at ~shaded ~x ~y =
  List.find_opt
    (fun control ->
      match place_on ~shaded control with
      | Some b ->
          x >= b.x && x < b.x + b.width && y >= b.y && y < b.y + b.height
      | None -> false)
    controls

(* How wide a slider's thumb is, and how far it runs. *)
let strip_thumb = (3, 14)

let thumb ~shaded = function
  | Volume -> Some (14, 51)
  | Balance -> Some (14, 24)
  | Position -> Some (if shaded then strip_thumb else (29, 219))
  | Menu | Minimize | Shade | Close | Previous | Play | Pause | Stop | Next
  | Open | Shuffle | Repeat | Equalizer | Playlist | Visualiser | Double_size
  | Time | Visual ->
      None

let value_at ~shaded control ~x =
  let value (b : Pixel_canvas.box) (wide, run) =
    let along = x - b.x - (wide / 2) in
    let along = Int.max 0 (Int.min run along) in
    let value = Float.of_int along /. Float.of_int run in
    match control with
    | Balance -> (value *. 2.) -. 1.
    | Menu | Minimize | Shade | Close | Previous | Play | Pause | Stop | Next
    | Open | Shuffle | Repeat | Volume | Position | Equalizer | Playlist
    | Visualiser | Double_size | Time | Visual ->
        value
  in
  match (place_on ~shaded control, thumb ~shaded control) with
  | Some place, Some thumb -> Some (value place thumb)
  | (Some _ | None), _ -> None

let held value = Float.max 0. (Float.min 1. value)
let part value n = Float.to_int (Float.round (held value *. Float.of_int n))

(* text.bmp's characters, 5 by 6 each, a row a string. *)
let glyphs =
  [
    "ABCDEFGHIJKLMNOPQRSTUVWXYZ\"@   ";
    "0123456789_.:()-'!_+\\/[]^&%,=$#";
    "   ?*";
  ]

let glyph_width = 5
let glyph_height = 6

let glyph c =
  let c =
    match Char.uppercase_ascii c with
    | '{' | '<' -> '['
    | '}' | '>' -> ']'
    | '`' -> '\''
    | ';' -> ':'
    | '|' -> '/'
    | '~' -> '-'
    | c -> c
  in
  let rec find row = function
    | [] -> (30, 0)
    | line :: lines -> (
        match String.index_opt line c with
        | Some column when c <> ' ' -> (column, row)
        | Some _ | None -> find (row + 1) lines)
  in
  find 0 glyphs

(* A character a glyph, whatever its bytes: one no skin has is a blank. *)
let characters text =
  String.fold_left
    (fun cs c -> if Char.code c land 0xC0 = 0x80 then cs else c :: cs)
    [] text
  |> List.rev

let text_width text = List.length (characters text) * glyph_width

let write ?room skin text ~x ~y =
  let picture = Skin.picture skin Text in
  List.mapi
    (fun i c ->
      let column, row = glyph c in
      Pixel_canvas.Piece
        {
          picture;
          from =
            box (column * glyph_width) (row * glyph_height) glyph_width
              glyph_height;
          x = x + (i * glyph_width);
          y;
        })
    (match room with
    | Some room -> List.take (Int.max 0 (room / glyph_width)) (characters text)
    | None -> characters text)

let title_width = 154
let runs title = text_width title > title_width
let between_rounds = "  ***  "

(* A title wider than its place runs round and round. *)
let title_marks skin { title; scroll; _ } =
  let picture = Skin.picture skin Text in
  let cs = characters title in
  let fits = not (runs title) in
  let cs = if fits then cs else cs @ characters between_rounds in
  let length = List.length cs * glyph_width in
  let start = if fits || length = 0 then 0 else -(scroll mod length) in
  let draw first =
    List.concat
      (List.mapi
         (fun i c ->
           let column, row = glyph c in
           let x = first + (i * glyph_width) in
           let cut = Int.max 0 (-x) in
           let wide = Int.min glyph_width (title_width - x) - cut in
           if wide <= 0 then []
           else
             [
               Pixel_canvas.Piece
                 {
                   picture;
                   from =
                     box
                       ((column * glyph_width) + cut)
                       (row * glyph_height) wide glyph_height;
                   x = 111 + x + cut;
                   y = 27;
                 };
             ])
         cs)
  in
  if fits then draw 0 else draw start @ draw (start + length)

let high = 16

(* A bar's colours are its height's, so a low one is the foot of the tallest. *)
let draw_bars (visual : Skin.visual) t ~x ~y ~step ~wide ~tall =
  List.concat
    (List.init Spectrum.bars (fun i ->
         let x = x + (i * step) in
         let level = part (Spectrum.bar t i) tall in
         let peak = part (Spectrum.peak t i) tall in
         let at level = high - (level * high / tall) in
         (if level = 0 then []
          else
            [
              Pixel_canvas.Piece
                {
                  picture = visual.bar;
                  from = box 0 (at level) wide level;
                  x;
                  y = y + tall - level;
                };
            ])
         @
         if peak = 0 then []
         else
           [ Pixel_canvas.Fill (visual.peak, box x (y + tall - peak) wide 1) ]))

let draw_wave (visual : Skin.visual) wave =
  let place = place Visual in
  let count = Array.length wave in
  if count = 0 then []
  else
    let row x =
      let value = wave.(x * count / place.width) in
      let along = (1. -. Float.max (-1.) (Float.min 1. value)) /. 2. in
      part along (high - 1)
    in
    let color y =
      let out = Int.abs (y - (high / 2)) / 2 in
      Option.value (List.nth_opt visual.wave out) ~default:visual.peak
    in
    List.init place.width (fun x ->
        let y = row x in
        let before = if x = 0 then y else row (x - 1) in
        let top = Int.min y before and bottom = Int.max y before in
        Pixel_canvas.Fill
          (color y, box (place.x + x) (place.y + top) 1 (bottom - top + 1)))

let draw_heard skin heard =
  let visual = Skin.visual skin in
  let place = place Visual in
  let ground =
    Pixel_canvas.Piece
      {
        picture = visual.ground;
        from = box 0 0 place.width place.height;
        x = place.x;
        y = place.y;
      }
  in
  match heard with
  | None -> []
  | Some (Bars t) ->
      ground
      :: draw_bars visual t ~x:place.x ~y:place.y ~step:4 ~wide:3 ~tall:high
  | Some (Wave wave) -> ground :: draw_wave visual wave

let draw_whole skin shown =
  let piece sheet (x, y) (width, height) (at_x, at_y) =
    Pixel_canvas.Piece
      {
        picture = Skin.picture skin sheet;
        from = box x y width height;
        x = at_x;
        y = at_y;
      }
  in
  let is_pressed control = Option.equal equal (Some control) shown.pressed in
  let button control sheet ~up ~down =
    let b = place control in
    piece sheet
      (if is_pressed control then down else up)
      (b.width, b.height) (b.x, b.y)
  in
  (* A button of the row, its pressed look under it. *)
  let key control x =
    let b = place control in
    button control Buttons ~up:(x, 0) ~down:(x, b.height)
  in
  let switch control x on =
    let y = if on then 30 else 0 in
    button control Switches ~up:(x, y) ~down:(x, y + 15)
  in
  let toggle control x on =
    let y = if on then 73 else 61 in
    button control Switches ~up:(x, y) ~down:(x + 46, y)
  in
  let digit n x = piece Numbers (n * 9, 0) (9, 13) (x, 26) in
  let small text x = write skin text ~x ~y:43 in
  let number width x = function
    | Some n -> small (Printf.sprintf "%*d" width n) x
    | None -> []
  in
  let channel ~x ~from ~wide lit =
    piece Channels (from, if lit then 0 else 12) (wide, 12) (x, 41)
  in
  let level = part shown.volume 27 in
  let lean = part (Float.abs shown.balance) 27 in
  let thumb_x control = if is_pressed control then 0 else 15 in
  let time =
    match shown.time with
    | None -> []
    | Some time ->
        let seconds = Int.abs time in
        let minutes = Int.min 99 (seconds / 60) and seconds = seconds mod 60 in
        (* A skin has no minus of its own: it is the middle of its 2. *)
        (if time < 0 then [ piece Numbers (20, 6) (5, 1) (40, 32) ] else [])
        @ [
            digit (minutes / 10) 48;
            digit (minutes mod 10) 60;
            digit (seconds / 10) 78;
            digit (seconds mod 10) 90;
          ]
  in
  let status =
    piece Status
      ((match shown.status with Playing -> 0 | Paused -> 9 | Stopped -> 18), 0)
      (9, 9) (26, 28)
  in
  let position =
    match shown.position with
    | None -> []
    | Some at ->
        [
          piece Position (0, 0) (248, 10) (16, 72);
          piece Position
            ((if is_pressed Position then 278 else 248), 0)
            (29, 10)
            (16 + part at 219, 72);
        ]
  in
  List.concat
    [
      [
        piece Main (0, 0) (width, whole_height) (0, 0);
        piece Titlebar (27, 0) (275, 14) (0, 0);
        button Menu Titlebar ~up:(0, 0) ~down:(0, 9);
        button Minimize Titlebar ~up:(9, 0) ~down:(9, 9);
        button Shade Titlebar ~up:(0, 18) ~down:(9, 18);
        button Close Titlebar ~up:(18, 0) ~down:(18, 9);
        status;
        channel ~x:212 ~from:29 ~wide:27
          (Option.equal Bool.equal (Some false) shown.stereo);
        channel ~x:239 ~from:0 ~wide:29
          (Option.equal Bool.equal (Some true) shown.stereo);
        piece Volume (0, level * 15) (68, 13) (107, 57);
        piece Volume
          (thumb_x Volume, 422)
          (14, 11)
          (107 + part shown.volume 51, 58);
        piece Balance (9, lean * 15) (38, 13) (177, 57);
        piece Balance
          (thumb_x Balance, 422)
          (14, 11)
          (177 + part ((shown.balance +. 1.) /. 2.) 24, 58);
        key Previous 0;
        key Play 23;
        key Pause 46;
        key Stop 69;
        key Next 92;
        key Open 114;
        switch Shuffle 28 shown.shuffle;
        switch Repeat 0 shown.repeat;
        toggle Equalizer 0 shown.equalizer;
        toggle Playlist 23 shown.playlist;
      ];
      time;
      title_marks skin shown;
      number 3 111 shown.kbps;
      number 2 156 shown.khz;
      position;
      draw_heard skin shown.heard;
    ]

(* The strip has no room for a button's pressed look but its title's. *)
let draw_strip skin shown =
  let piece (x, y) (width, height) (at_x, at_y) =
    Pixel_canvas.Piece
      {
        picture = Skin.picture skin Titlebar;
        from = box x y width height;
        x = at_x;
        y = at_y;
      }
  in
  let button control ~up ~down =
    let b = place control in
    let pressed = Option.equal equal (Some control) shown.pressed in
    piece (if pressed then down else up) (b.width, b.height) (b.x, b.y)
  in
  let time =
    match shown.time with
    | None -> []
    | Some time ->
        let seconds = Int.abs time in
        (if time < 0 then write skin "-" ~x:129 ~y:4 else [])
        @
        let two n x = write skin (Printf.sprintf "%02d" n) ~x ~y:4 in
        two (Int.min 99 (seconds / 60)) 134 @ two (seconds mod 60) 147
  in
  let position =
    match shown.position with
    | None -> []
    | Some at ->
        let wide, run = strip_thumb in
        let along = part at run in
        let from =
          if along < run / 3 then 20 else if along > run * 2 / 3 then 23 else 17
        in
        [
          piece (0, 36) (17, 7) (226, 4);
          piece (from, 36) (wide, 7) (226 + along, 4);
        ]
  in
  List.concat
    [
      [
        piece (27, 29) (width, strip_height) (0, 0);
        button Menu ~up:(0, 0) ~down:(0, 9);
        button Minimize ~up:(9, 0) ~down:(9, 9);
        button Shade ~up:(0, 27) ~down:(9, 27);
        button Close ~up:(18, 0) ~down:(18, 9);
      ];
      time;
      position;
      (match shown.heard with
      | Some (Bars t) ->
          draw_bars (Skin.visual skin) t ~x:79 ~y:5 ~step:2 ~wide:1 ~tall:5
      | Some (Wave _) | None -> []);
    ]

let draw skin shown =
  if shown.shaded then draw_strip skin shown else draw_whole skin shown

module Picture = Guitype.Picture

(* A picture being drawn, its pixels blue, green, red and opaque. *)
type sheet = { width : int; height : int; pixels : Bytes.t }

let sheet width height =
  { width; height; pixels = Bytes.make (width * height * 4) '\255' }

let body = 0x343a48
let body_dark = 0x232833
let light = 0x5a6377
let shade = 0x161a22
let well = 0x0d1218
let lit = 0x7fe3c4
let face = 0xd7dde8

let dot s x y rgb =
  if x >= 0 && y >= 0 && x < s.width && y < s.height then (
    let at = ((y * s.width) + x) * 4 in
    Bytes.set_uint16_le s.pixels at (rgb land 0xffff);
    Bytes.set_uint8 s.pixels (at + 2) (rgb lsr 16))

let fill s x y width height rgb =
  for row = y to y + height - 1 do
    for column = x to x + width - 1 do
      dot s column row rgb
    done
  done

(* From [top] to [bottom], down. *)
let slope s x y width height top bottom =
  for row = 0 to height - 1 do
    let mix shift =
      let a = (top lsr shift) land 0xff and b = (bottom lsr shift) land 0xff in
      (a + ((b - a) * row / Int.max 1 (height - 1))) lsl shift
    in
    fill s x (y + row) width 1 (mix 16 lor mix 8 lor mix 0)
  done

let edge s x y width height top bottom =
  fill s x y width 1 top;
  fill s x y 1 height top;
  fill s x (y + height - 1) width 1 bottom;
  fill s (x + width - 1) y 1 height bottom

let sunk s x y width height =
  fill s x y width height well;
  edge s x y width height shade light

let button s x y width height ~down =
  if down then (
    slope s x y width height body_dark body;
    edge s x y width height shade light)
  else (
    slope s x y width height 0x4b5468 body_dark;
    edge s x y width height 0x7a859c shade)

(* Letters four pixels by five, a hexadecimal digit a row. *)
let letters =
  [
    ('A', "69F99");
    ('B', "E9E9E");
    ('C', "78887");
    ('D', "E999E");
    ('E', "F8E8F");
    ('F', "F8E88");
    ('G', "78B97");
    ('H', "99F99");
    ('I', "E444E");
    ('J', "11196");
    ('K', "9ACA9");
    ('L', "8888F");
    ('M', "9FF99");
    ('N', "9DB99");
    ('O', "69996");
    ('P', "E9E88");
    ('Q', "699A5");
    ('R', "E9EA9");
    ('S', "7861E");
    ('T', "E4444");
    ('U', "99996");
    ('V', "999A4");
    ('W', "99FF9");
    ('X', "99699");
    ('Y', "9971E");
    ('Z', "F168F");
    ('"', "AA000");
    ('@', "69B87");
    ('0', "6BD96");
    ('1', "26227");
    ('2', "E168F");
    ('3', "E161E");
    ('4', "99F11");
    ('5', "F8E1E");
    ('6', "68E96");
    ('7', "F1244");
    ('8', "69696");
    ('9', "69716");
    ('_', "0000F");
    ('.', "00004");
    (':', "04040");
    ('(', "24442");
    (')', "42224");
    ('-', "00F00");
    ('\'', "44000");
    ('!', "44404");
    ('+', "04E40");
    ('\\', "84421");
    ('/', "12488");
    ('[', "64446");
    (']', "62226");
    ('^', "4A000");
    ('&', "4A4A5");
    ('%', "92449");
    (',', "00048");
    ('=', "0F0F0");
    ('$', "7A65E");
    ('#', "AFAFA");
    ('?', "E1604");
    ('*', "A4A00");
  ]

let letter s x y c rgb =
  Option.iter
    (String.iteri (fun row digit ->
         let bits =
           match digit with
           | '0' .. '9' -> Char.code digit - Char.code '0'
           | digit -> Char.code digit - Char.code 'A' + 10
         in
         for column = 0 to 3 do
           if bits land (8 lsr column) <> 0 then
             dot s (x + column) (y + row) rgb
         done))
    (List.assoc_opt c letters)

let write s x y text rgb =
  String.iteri (fun i c -> letter s (x + (i * 5)) y c rgb) text

(* Marks for what a button does, a string a row. *)
let mark s x y rows rgb =
  List.iteri
    (fun row ->
      String.iteri (fun column c ->
          if c = '#' then dot s (x + column) (y + row) rgb))
    rows

let play = [ "#...."; "###.."; "#####"; "#####"; "#####"; "###.."; "#...." ]

let play_back =
  [ "....#"; "..###"; "#####"; "#####"; "#####"; "..###"; "....#" ]

let main () =
  let s = sheet Face.width (Face.height ~shaded:false) in
  slope s 0 0 s.width s.height body body_dark;
  edge s 0 0 s.width s.height light shade;
  sunk s 10 22 93 42;
  List.iter (fun y -> fill s 73 y 2 2 lit) [ 30; 35 ];
  sunk s 107 23 160 14;
  sunk s 108 40 22 12;
  write s 133 43 "KBPS" face;
  sunk s 153 40 17 12;
  write s 173 43 "KHZ" face;
  s

let roll_up = [ "#####"; "#...#"; "....."; "....."; "....." ]
let roll_down = [ "#####"; "#...#"; "#...#"; "#...#"; "#####" ]

let titlebar () =
  let s = sheet 302 43 in
  slope s 27 0 275 14 0x55607a body_dark;
  List.iter
    (fun y ->
      fill s 47 y 100 1 light;
      fill s 182 y 85 1 light)
    [ 5; 8 ];
  write s 152 4 "DITTY" face;
  let small x rows =
    button s x 0 9 9 ~down:false;
    button s x 9 9 9 ~down:true;
    mark s (x + 2) 2 rows face;
    mark s (x + 2) 11 rows lit
  in
  small 0 [ "....."; "#####"; "....."; "#####" ];
  small 9 [ "....."; "....."; "....."; "#####" ];
  small 18 [ "#...#"; ".#.#."; "..#.."; ".#.#."; "#...#" ];
  (* Rolling up and down, and the strip. *)
  List.iter
    (fun (y, rows) ->
      button s 0 y 9 9 ~down:false;
      button s 9 y 9 9 ~down:true;
      mark s 2 (y + 2) rows face;
      mark s 11 (y + 2) rows lit)
    [ (18, roll_up); (27, roll_down) ];
  sunk s 0 36 17 7;
  List.iter (fun x -> fill s x 36 3 7 lit) [ 17; 20; 23 ];
  slope s 27 29 275 14 0x55607a body_dark;
  edge s 27 29 275 14 light shade;
  write s 45 33 "DITTY" face;
  List.iter (fun y -> fill s 74 y 48 1 light) [ 34; 37 ];
  sunk s 152 31 33 10;
  List.iter (fun y -> dot s 172 y lit) [ 34; 37 ];
  List.iter
    (fun (x, rows) -> mark s (27 + x) 33 rows face)
    [
      (170, List.map (fun row -> "#" ^ row) play_back);
      (179, play);
      (188, [ "##.##"; "##.##"; "##.##"; "##.##"; "##.##"; "##.##"; "##.##" ]);
      ( 198,
        [ "......"; "######"; "######"; "######"; "######"; "######"; "......" ]
      );
      (207, List.map (fun row -> row ^ "#") play);
      ( 217,
        [
          "...#...";
          "..###..";
          ".#####.";
          "#######";
          ".......";
          "#######";
          "#######";
        ] );
    ];
  s

let buttons () =
  let s = sheet 136 36 in
  let bar = List.map (fun _row -> "##") play in
  let key x width height marks =
    List.iter
      (fun down ->
        let y = if down then height else 0 in
        button s x y width height ~down;
        List.iter
          (fun (left, rows) ->
            mark s (x + left)
              (y + ((height - 7) / 2))
              rows
              (if down then lit else face))
          marks)
      [ false; true ]
  in
  key 0 23 18 [ (7, bar); (10, play_back) ];
  key 23 23 18 [ (9, play) ];
  key 46 23 18 [ (8, bar); (12, bar) ];
  key 69 23 18 [ (8, List.map (fun _row -> "#######") play) ];
  key 92 22 18 [ (6, play); (12, bar) ];
  key 114 22 16
    [ (8, [ "..#.."; ".###."; "#####"; "#####"; "....."; "#####"; "#####" ]) ];
  s

(* Seven bars, from the top one round to the middle one. *)
let numbers () =
  let s = sheet 99 13 in
  fill s 0 0 99 13 well;
  let bars = [ 0x3f; 0x06; 0x5b; 0x4f; 0x66; 0x6d; 0x7d; 0x07; 0x7f; 0x6f ] in
  List.iteri
    (fun n bars ->
      let x = n * 9 in
      List.iteri
        (fun i (left, top, width, height) ->
          if bars land (1 lsl i) <> 0 then
            fill s (x + left) top width height lit)
        [
          (2, 0, 5, 2);
          (6, 1, 2, 6);
          (6, 6, 2, 6);
          (2, 11, 5, 2);
          (1, 6, 2, 6);
          (1, 1, 2, 6);
          (2, 6, 5, 1);
        ])
    bars;
  s

let status () =
  let s = sheet 42 9 in
  fill s 0 0 42 9 well;
  mark s 2 1 play lit;
  fill s 10 1 2 7 lit;
  fill s 14 1 2 7 lit;
  fill s 19 1 7 7 lit;
  s

let channels () =
  let s = sheet 56 24 in
  fill s 0 0 56 24 body;
  List.iter
    (fun (y, rgb) ->
      write s 0 (y + 4) "STEREO" rgb;
      write s 33 (y + 4) "MONO" rgb)
    [ (0, lit); (12, 0x596173) ];
  s

let thumb s x y width height ~down =
  button s x y width height ~down;
  fill s
    (x + (width / 2) - 1)
    (y + 2) 2 (height - 4)
    (if down then lit else face)

(* Twenty-eight grooves, each fuller, and a thumb pressed and not. *)
let levels ~left ~width ~part =
  let s = sheet (Int.max 29 (left + width)) 433 in
  for level = 0 to 27 do
    let y = level * 15 in
    fill s 0 y s.width 15 0x2c323f;
    sunk s left (y + 4) width 5;
    let from, upto = part level in
    fill s (left + 1 + from) (y + 5) (upto - from) 3 lit
  done;
  thumb s 0 422 14 11 ~down:true;
  thumb s 15 422 14 11 ~down:false;
  s

let volume () =
  levels ~left:0 ~width:68 ~part:(fun level -> (0, level * 66 / 27))

let balance () =
  levels ~left:9 ~width:38 ~part:(fun level ->
      (18 - (level * 18 / 27), 18 + (level * 18 / 27)))

let toggles s =
  List.iter
    (fun (x, y, down, rgb) ->
      button s x y 23 12 ~down;
      button s (x + 23) y 23 12 ~down;
      write s (x + 7) (y + 4) "EQ" rgb;
      write s (x + 30) (y + 4) "PL" rgb)
    [
      (0, 61, false, face);
      (46, 61, true, face);
      (0, 73, false, lit);
      (46, 73, true, lit);
    ]

let switches () =
  let s = sheet 92 85 in
  fill s 0 0 92 85 0x2c323f;
  List.iter
    (fun (y, down, rgb) ->
      button s 0 y 28 15 ~down;
      write s 5 (y + 5) "REP" rgb;
      button s 28 y 47 15 ~down;
      write s 34 (y + 5) "SHUFFLE" rgb)
    [ (0, false, face); (15, true, face); (30, false, lit); (45, true, lit) ];
  toggles s;
  s

let title_bar s x y width text =
  slope s x y width 14 0x55607a body_dark;
  List.iter (fun row -> fill s (x + 6) (y + row) (width - 24) 1 light) [ 5; 8 ];
  let wide = (String.length text * 5) + 8 in
  let left = x + ((width - wide) / 2) in
  slope s left y wide 14 0x55607a body_dark;
  write s (left + 4) (y + 4) text face

let close s x y =
  button s x y 9 9 ~down:false;
  mark s (x + 2) (y + 2) [ "#...#"; ".#.#."; "..#.."; ".#.#."; "#...#" ] face

let shade_button s x y rows =
  button s x y 9 9 ~down:false;
  mark s (x + 2) (y + 2) rows face

let equalizer_strip () =
  let s = sheet 275 37 in
  slope s 0 0 275 14 0x55607a body_dark;
  edge s 0 0 275 14 light shade;
  write s 6 4 "EQUALIZER" face;
  sunk s 61 3 97 9;
  sunk s 164 3 43 9;
  shade_button s 254 3 roll_down;
  close s 264 3;
  fill s 1 30 9 7 lit;
  fill s 11 30 9 7 lit;
  s

let equalizer () =
  let s = sheet 275 315 in
  fill s 0 0 275 315 body;
  slope s 0 0 275 116 body body_dark;
  edge s 0 0 275 116 light shade;
  sunk s 84 15 117 23;
  write s 18 104 "PRE" face;
  List.iteri
    (fun i text ->
      let wide = String.length text * 5 in
      write s (85 + (i * 18) - (wide / 2)) 104 text face)
    [ "60"; "170"; "310"; "600"; "1K"; "3K"; "6K"; "12K"; "14K"; "16K" ];
  title_bar s 0 134 275 "EQUALIZER";
  close s 264 137;
  shade_button s 254 137 roll_up;
  List.iter
    (fun (x, rgb) ->
      button s x 119 26 12 ~down:false;
      write s (x + 8) 123 "ON" rgb)
    [ (10, face); (69, lit) ];
  List.iter
    (fun (x, rgb) ->
      button s x 119 32 12 ~down:false;
      write s (x + 6) 123 "AUTO" rgb)
    [ (36, face); (95, lit) ];
  button s 224 164 44 12 ~down:false;
  write s 229 168 "PRESETS" face;
  button s 0 164 11 11 ~down:false;
  fill s 2 169 7 1 face;
  button s 0 176 11 11 ~down:true;
  for frame = 0 to 27 do
    let x = 13 + (frame mod 14 * 15) and y = if frame < 14 then 164 else 229 in
    fill s x y 14 63 0x2c323f;
    sunk s (x + 4) y 6 63;
    let from = Int.min 13 frame and upto = Int.max 13 frame in
    fill s (x + 5) (y + 61 - (upto * 2)) 4 (Int.max 1 ((upto - from) * 2)) lit
  done;
  fill s 0 294 113 19 well;
  fill s 0 303 113 1 0x24303a;
  fill s 115 294 1 19 lit;
  s

let playlist () =
  let s = sheet 280 186 in
  fill s 0 0 280 186 body;
  let bar x width =
    slope s x 0 width 14 0x55607a body_dark;
    fill s x 14 width 6 body;
    fill s x 19 width 1 shade
  in
  bar 0 25;
  List.iter (fun row -> fill s 6 row 19 1 light) [ 5; 8 ];
  fill s 0 0 1 20 light;
  bar 26 100;
  write s 56 4 "PLAYLIST" face;
  bar 127 25;
  List.iter (fun row -> fill s 127 row 25 1 light) [ 5; 8 ];
  bar 153 25;
  List.iter (fun row -> fill s 153 row 10 1 light) [ 5; 8 ];
  close s 167 3;
  shade_button s 157 3 roll_up;
  (* The strip. *)
  List.iter
    (fun (x, y, width) ->
      slope s x y width 14 0x55607a body_dark;
      fill s x (y + 2) width 10 well)
    [ (72, 42, 25); (72, 57, 25); (99, 42, 50) ];
  fill s 72 42 2 14 light;
  slope s 121 42 28 14 0x55607a body_dark;
  shade_button s 128 45 roll_down;
  close s 138 45;
  fill s 177 0 1 20 shade;
  slope s 179 0 25 38 body body_dark;
  (* The sides. *)
  fill s 0 42 1 29 light;
  fill s 11 42 1 29 shade;
  fill s 31 42 1 29 light;
  fill s 36 42 8 29 well;
  fill s 50 42 1 29 shade;
  button s 52 53 8 18 ~down:false;
  button s 61 53 8 18 ~down:true;
  (* The foot. *)
  slope s 0 72 125 38 body body_dark;
  slope s 126 72 150 38 body body_dark;
  fill s 12 72 113 1 light;
  fill s 126 72 130 1 light;
  fill s 0 72 1 38 light;
  fill s 0 109 125 1 shade;
  fill s 126 109 150 1 shade;
  fill s 275 72 1 38 shade;
  List.iter
    (fun (x, text) ->
      button s x 80 22 18 ~down:false;
      write s (x + ((23 - (String.length text * 5)) / 2)) 87 text face)
    [ (14, "ADD"); (43, "REM"); (72, "SEL"); (101, "MISC"); (232, "LIST") ];
  sunk s 131 81 96 10;
  sunk s 188 93 38 10;
  List.iteri
    (fun i rows -> mark s (131 + (i * 10)) 95 rows face)
    [
      [ "#..#."; "#.##."; "####."; "#.##."; "#..#." ];
      [ "#...."; "###.."; "#####"; "###.."; "#...." ];
      [ "##.##"; "##.##"; "##.##"; "##.##"; "##.##" ];
      [ "#####"; "#####"; "#####"; "#####"; "#####" ];
      [ "#..#."; "##.#."; "####."; "##.#."; "#..#." ];
      [ "..#.."; ".###."; "#####"; "....."; "#####" ];
    ];
  List.iter
    (fun i ->
      for j = 0 to i do
        dot s (272 - (j * 3)) (106 - ((i - j) * 3)) light
      done)
    [ 0; 1; 2 ];
  s

let colors : Skin.colors =
  let rgb packed =
    Guitype.Color.rgb ~red:(packed lsr 16)
      ~green:((packed lsr 8) land 0xff)
      ~blue:(packed land 0xff)
  in
  {
    normal = rgb lit;
    current = rgb 0xffffff;
    background = rgb well;
    selected = rgb 0x2f4a63;
  }

let position () =
  let s = sheet 307 10 in
  fill s 0 0 307 10 0x2c323f;
  sunk s 0 2 248 6;
  thumb s 248 0 29 10 ~down:false;
  thumb s 278 0 29 10 ~down:true;
  s

let text () =
  let s = sheet 155 18 in
  fill s 0 0 155 18 well;
  List.iter
    (fun (c, _) ->
      let column, row = Face.glyph c in
      letter s (column * 5) (row * 6) c lit)
    letters;
  s

let skin =
  let drawn s =
    Picture.make ~width:s.width ~height:s.height (Bytes.to_string s.pixels)
  in
  let main = drawn (main ()) and titlebar = drawn (titlebar ()) in
  let buttons = drawn (buttons ()) and numbers = drawn (numbers ()) in
  let status = drawn (status ()) and channels = drawn (channels ()) in
  let volume = drawn (volume ()) and balance = drawn (balance ()) in
  let switches = drawn (switches ()) and position = drawn (position ()) in
  let text = drawn (text ()) in
  let equalizer_strip = drawn (equalizer_strip ()) in
  let equalizer = drawn (equalizer ()) and playlist = drawn (playlist ()) in
  let rgb packed =
    Guitype.Color.rgb ~red:(packed lsr 16)
      ~green:((packed lsr 8) land 0xff)
      ~blue:(packed land 0xff)
  in
  (* A bar pales towards its top. *)
  let bar =
    List.init 16 (fun row ->
        let mix shift =
          let low = (0x2c6f78 lsr shift) land 0xff in
          let high = (lit lsr shift) land 0xff in
          (low + ((high - low) * (15 - row) / 15)) lsl shift
        in
        rgb (mix 16 lor mix 8 lor mix 0))
  in
  let visual =
    [ rgb well; rgb 0x1b242d ]
    @ bar
    @ List.map rgb [ lit; 0x6ccfb2; 0x5abaa0; 0x4aa08a; 0x3d8675; face ]
  in
  Skin.make ~visual colors (function
    | Main -> main
    | Titlebar -> titlebar
    | Buttons -> buttons
    | Numbers -> numbers
    | Status -> status
    | Channels -> channels
    | Volume -> volume
    | Balance -> balance
    | Switches -> switches
    | Position -> position
    | Text -> text
    | Equalizer -> equalizer
    | Equalizer_strip -> equalizer_strip
    | Playlist -> playlist)

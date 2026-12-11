module Surface = Visualiser.Surface
module Levels = Visualiser.Levels
module Formula = Visualiser.Formula
module Preset = Visualiser.Preset
module Milkdrop = Visualiser.Milkdrop
module Pack = Visualiser.Pack
module Style = Visualiser.Style
module Show = Visualiser.Show
module Picture = Guitype.Picture

let window = Player.Spectrum.window
let white : Surface.color = { red = 1.; green = 1.; blue = 1. }
let lit = Surface.light white
let same u v = (u, v)

(* A pixel of it, as 0xRRGGBB. *)
let pixel surface x y =
  let (p : Picture.t) = Surface.picture surface Surface.plain in
  let at = ((y * Surface.width surface) + x) * 4 in
  Int32.to_int (String.get_int32_le p.pixels at) land 0xffffff

(* A white dot in the middle, after it. *)
let warped corners ~fade =
  let s = Surface.black ~width:96 ~height:60 in
  Surface.dot s lit 48. 30.;
  Surface.warp s corners ~wrap:true ~fade;
  s

let check = Alcotest.(check int)

let light_adds_up () =
  let s = Surface.black ~width:4 ~height:3 in
  check "black" 0 (pixel s 1 1);
  Surface.dot s (Surface.light { red = 0.5; green = 0.; blue = 0.25 }) 1. 1.;
  check "a dot" 0x7f003f (pixel s 1 1);
  Surface.dot s lit 1. 1.;
  Surface.dot s lit 1. 1.;
  check "no brighter than white" 0xffffff (pixel s 1 1);
  check "nothing beside it" 0 (pixel s 2 1);
  List.iter
    (fun (x, y) -> Surface.dot s lit x y)
    [ (-1., 0.); (99., 1.); (Float.nan, 1.); (1., Float.infinity) ];
  Surface.line s lit (-50., 0.) (Float.nan, 2.);
  Surface.line s lit (0., 0.) (1e12, 0.);
  Surface.line s lit (-3., 2.) (9., 2.);
  check "a line past both edges" 0xffffff (pixel s 2 2);
  Alcotest.check_raises "no pixels"
    (Invalid_argument "Surface.black: no pixels") (fun () ->
      ignore (Surface.black ~width:0 ~height:1 : Surface.t))

let a_picture_moves () =
  let still = warped (Surface.corners same) ~fade:white in
  check "still" 0xffffff (pixel still 48 30);
  let half : Surface.color = { red = 0.5; green = 1.; blue = 1. } in
  let faded = warped (Surface.corners same) ~fade:half in
  check "fades by its colours" 0x80ffff (pixel faded 48 30);
  let left = Surface.corners (fun u v -> (u +. (10. /. 96.), v)) in
  let moved = warped left ~fade:white in
  Alcotest.(check bool) "moves" true (pixel moved 38 30 > 0xf00000);
  let round = Surface.corners (fun u v -> (u +. 5., v -. 7.)) in
  check "around the edges" 0xffffff (pixel (warped round ~fade:white) 48 30);
  let nowhere = Surface.corners (fun _u _v -> (Float.nan, Float.infinity)) in
  ignore (warped nowhere ~fade:white : Surface.t);
  Alcotest.check_raises "no grid"
    (Invalid_argument "Surface.warp: not the grid's corners") (fun () ->
      ignore (warped [||] ~fade:white : Surface.t))

let tone loud =
  Array.init window (fun i ->
      loud *. Float.sin (2. *. Float.pi *. 100. *. Float.of_int i /. 44100.))

let loud_is_beside_usual () =
  let rec after n loud t =
    if n = 0 then t
    else after (n - 1) loud (Levels.next ~rate:44100 (tone loud) t)
  in
  let bass t = (Levels.now t).bass in
  let near = Alcotest.(check (float 0.1)) in
  near "in silence" 1. (bass (after 100 0. Levels.start));
  let usual = after 200 0.1 Levels.start in
  near "as usual" 1. (bass usual);
  Alcotest.(check bool) "louder" true (bass (after 1 0.3 usual) > 2.);
  Alcotest.(check bool) "quieter" true (bass (after 1 0.01 usual) < 0.5);
  Alcotest.(check bool) "time passes" true (Levels.turned usual > 0.)

let moment : Visualiser.Moment.t =
  {
    elapsed = Mtime.Span.(33 * ms);
    levels = Levels.start;
    left = tone 1.;
    right = tone 0.5;
    loudness = Player.Spectrum.loudness ~rate:44100 (tone 1.);
  }

let near = Alcotest.(check (float 1e-6))

let formulas_count () =
  let result text =
    let machine = Formula.machine ~seed:1 in
    let scope = Formula.scope machine in
    Formula.rest machine;
    match Formula.compile scope text with
    | Error why -> Alcotest.failf "%s: %s" text why
    | Ok program ->
        Formula.run program;
        Formula.get (Formula.variable scope "x")
  in
  List.iter
    (fun (text, value) -> near text value (result text))
    [
      ("", 0.);
      ("x = 1 + 2 * 3;", 7.);
      ("X = 2; x = x * x", 4.);
      ("x = -2 + 5 % 3", 0.);
      ("x = if(above(2, 1), 3, 4)", 3.);
      ("x = sin(0) + cos(0)", 1.);
      ("x = min(3, max(1, 2)) - equal(1, 1)", 1.);
      ("x = x + 1; x = x + 1;", 2.);
      ("x = megabuf(99999999999)", 0.);
      ("loop(5, x = x + 1)", 5.);
    ];
  ignore (result "loop(1000000000, x = x + 1)" : float);
  ignore (result "x = 1 / 0; x = sqrt(-1); x = log(0)" : float);
  List.iter
    (fun text ->
      let scope = Formula.scope (Formula.machine ~seed:1) in
      Alcotest.(check bool)
        text true
        (Result.is_error (Formula.compile scope text)))
    [ "x = "; "x = (1"; "x = nothing_so_named(1)" ]

let preset text =
  match Preset.of_string text with
  | Ok preset -> preset
  | Error e -> Alcotest.failf "%s: %s" text (Preset.error_to_string e)

let presets_read () =
  let p =
    preset
      "[preset00]\r\n\
       fDecay=0.5\r\n\
       bWrap=1\r\n\
       per_frame_1=x = 1; // one\r\n\
       per_frame_2=y = 2;\r\n\
       nothing here\r\n\
       zoom=words"
  in
  near "a number" 0.5 (Preset.number p "fDecay" ~default:1.);
  near "what is not one" 3. (Preset.number p "zoom" ~default:3.);
  near "what is not there" 4. (Preset.number p "rot" ~default:4.);
  Alcotest.(check bool) "a flag" true (Preset.flag p "bWrap" ~default:false);
  let scope = Formula.scope (Formula.machine ~seed:1) in
  Alcotest.(check bool)
    "a program" true
    (Result.is_ok
       (Result.map Formula.run
          (Formula.compile scope (Preset.code p "per_frame_"))));
  near "of every line" 2. (Formula.get (Formula.variable scope "y"));
  Alcotest.(check bool)
    "one for a graphics processor" true
    (Result.is_error
       (Preset.of_string "PSVERSION=2\nwarp_1=`shader_body\nwarp_2=`{ }"))

(* The middle of what it has drawn after some frames. *)
let shown ?(width = 96) ?(height = 60) text =
  let preset = Milkdrop.make ~seed:1 (preset text) in
  let s = Surface.black ~width ~height in
  for _ = 1 to 5 do
    let look = Milkdrop.look preset moment ~width ~height in
    look.before ~strength:1. s;
    Surface.warp s look.corners ~wrap:look.wrap ~fade:look.fade;
    look.draw ~strength:1. s
  done;
  let look = Milkdrop.look preset moment ~width ~height in
  let (p : Picture.t) = Surface.picture s look.finish in
  Int32.to_int
    (String.get_int32_le p.pixels (((height / 2 * width) + (width / 2)) * 4))
  land 0xffffff

let square more =
  "fWaveAlpha=0\n\
   shapecode_0_enabled=1\n\
   shapecode_0_sides=4\n\
   shapecode_0_rad=0.5\n\
   shapecode_0_additive=0\n\
   shapecode_0_r=1\n\
   shapecode_0_g=0\n\
   shapecode_0_b=0\n\
   shapecode_0_a=1\n\
   shapecode_0_r2=1\n\
   shapecode_0_g2=0\n\
   shapecode_0_b2=0\n\
   shapecode_0_a2=1\n\
   fGammaAdj=1\n" ^ more

let presets_draw () =
  check "a red square" 0xff0000 (shown (square ""));
  check "turned blue by its program" 0x0000ff
    (shown (square "shape_0_per_frame1=r=0;r2=0;b=1;b2=1;"));
  check "inverted" 0x00ffff (shown (square "bInvert=1"));
  check "a program that is not one does nothing" 0xff0000
    (shown (square "per_frame_1=x = (1"));
  check "tinted, it still shows" 0xff0000
    (shown (square "fShader=1") lor 0xff0000);
  Alcotest.(check bool)
    "tinted, it is not black" true
    (shown (square "fShader=1") > 0x200000);
  List.iter
    (fun mode ->
      ignore
        (shown ~width:1 ~height:1
           (Printf.sprintf "nWaveMode=%d\nfWaveAlpha=1" mode)
          : int))
    [ 0; 1; 2; 3; 4; 5; 6; 7; 99; -1 ];
  ignore (shown "zoom=0\nwarp=1e30\nsx=0\nper_pixel_1=x=1/0;rot=log(-1);" : int)

let zip files =
  let ok = function
    | Ok value -> value
    | Error why -> Alcotest.failf "the test's own zip: %s" why
  in
  let archive =
    List.fold_left
      (fun archive (path, data) ->
        let file = ok (Zipc.File.deflate_of_binary_string data) in
        Zipc.add (ok (Zipc.Member.make ~path (File file))) archive)
      Zipc.empty files
  in
  ok (Zipc.to_binary_string archive)

let packs_open () =
  let names = List.map (fun (style : Style.t) -> style.name) in
  let data =
    zip
      [
        ("More/b.milk", "zoom=1");
        ("Best/a.milk", "zoom=1");
        ("Best/c.milk", "PSVERSION=2\nwarp_1=`shader_body");
        ("read me.txt", "");
      ]
  in
  match Pack.of_string data with
  | Error (`Pack _ as e) -> Alcotest.fail (Pack.error_to_string e)
  | Ok pack ->
      Alcotest.(check (list string))
        "all" [ "a"; "b"; "c" ]
        (names (Pack.all pack));
      Alcotest.(check (list string))
        "the best" [ "a"; "c" ]
        (names (Pack.best pack));
      Alcotest.(check (list bool))
        "which start" [ true; false ]
        (List.map
           (fun (style : Style.t) -> Option.is_some (style.start ~seed:1))
           (Pack.best pack));
      Alcotest.(check bool)
        "not a zip" true
        (Result.is_error (Pack.of_string "nothing"))

let style name text : Style.t =
  {
    name;
    start =
      (fun ~seed -> Some (Milkdrop.look (Milkdrop.make ~seed (preset text))));
  }

let broken : Style.t = { name = "broken"; start = (fun ~seed:_ -> None) }

let a_show_goes_on () =
  let show =
    Show.create
      ~choose:(fun _below -> 0)
      [ broken; style "one" ""; style "two" "fWaveAlpha=1" ]
  in
  let heard : Show.heard = { rate = 44100; left = tone 1.; right = tone 1. } in
  let frame ?(width = 64) ?(turns = true) elapsed =
    Show.frame show ~turns ~width ~height:40 ~elapsed heard
  in
  let first = Show.name show in
  let same_name = Option.equal String.equal in
  Alcotest.(check (option string)) "not a broken one" (Some "one") first;
  let changed name =
    Alcotest.(check bool) name true (not (same_name first (Show.name show)))
  in
  check "its size" 64 (Picture.width (frame Mtime.Span.(33 * ms)));
  check "another" 90 (Picture.width (frame ~width:90 Mtime.Span.(33 * ms)));
  Alcotest.(check (option string)) "the same" first (Show.name show);
  ignore (frame Mtime.Span.(26 * s) : Picture.t);
  changed "another in its time";
  ignore (frame Mtime.Span.(1 * s) : Picture.t);
  ignore (frame Mtime.Span.(2 * s) : Picture.t);
  let second = Show.name show in
  Show.turn show;
  Alcotest.(check bool)
    "or when asked" true
    (not (same_name second (Show.name show)));
  ignore (frame Mtime.Span.(1 * s) : Picture.t);
  let shown = Show.name show in
  ignore (frame ~turns:false Mtime.Span.(26 * s) : Picture.t);
  Alcotest.(check (option string)) "held" shown (Show.name show);
  Show.show show (style "three" "");
  Alcotest.(check (option string))
    "one asked for" (Some "three") (Show.name show);
  Show.show show broken;
  Alcotest.(check (option string))
    "not one broken" (Some "three") (Show.name show);
  Show.among show [ style "four" "" ];
  Show.turn show;
  Alcotest.(check (option string)) "among others" (Some "four") (Show.name show);
  Show.among show [];
  Show.turn show;
  Alcotest.(check (option string)) "among none" (Some "four") (Show.name show);
  let none = Show.create ~choose:(fun _below -> 0) [ broken ] in
  let (p : Picture.t) =
    Show.frame none ~turns:true ~width:1 ~height:1
      ~elapsed:Mtime.Span.(1 * s)
      heard
  in
  check "black with no styles" 0
    (Int32.to_int (String.get_int32_le p.pixels 0) land 0xffffff)

let () =
  Alcotest.run "visualiser"
    [
      ( "visualiser",
        [
          Alcotest.test_case "light adds up" `Quick light_adds_up;
          Alcotest.test_case "a picture moves" `Quick a_picture_moves;
          Alcotest.test_case "loud is beside usual" `Quick loud_is_beside_usual;
          Alcotest.test_case "formulas count" `Quick formulas_count;
          Alcotest.test_case "presets read" `Quick presets_read;
          Alcotest.test_case "presets draw" `Quick presets_draw;
          Alcotest.test_case "packs open" `Quick packs_open;
          Alcotest.test_case "a show goes on" `Quick a_show_goes_on;
        ] );
    ]

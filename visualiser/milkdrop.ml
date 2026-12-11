(* What the programs and the drawing of a frame share. Samples are from -1 to
   1. *)
type frame = {
  time : float;
  heard : float array;  (** As [heard_names]. *)
  q : float array;
  left : float array;
  right : float array;
  spectrum : (float array * float array) Lazy.t;
  width : float;
  height : float;
  aspect_x : float;
  aspect_y : float;
  wrap : bool;
}

type t = { next : Moment.t -> width:int -> height:int -> Look.t }

let look t = t.next

let heard_names =
  [|
    "time"; "fps"; "frame"; "progress";
    "bass"; "mid"; "treb"; "bass_att"; "mid_att"; "treb_att";
  |]
[@@ocamlformat "disable"]

let counted name count =
  Array.init count (fun i -> name ^ Int.to_string (i + 1))

let q_names = counted "q" 32
let t_names = counted "t" 8

(* A variable's name, what a preset's file calls it, and what it is in one
   that does not say. *)
let frame_numbers =
  [
    ("zoom", "zoom", 1.);
    ("zoomexp", "fZoomExponent", 1.);
    ("rot", "rot", 0.);
    ("warp", "warp", 1.);
    ("cx", "cx", 0.5);
    ("cy", "cy", 0.5);
    ("dx", "dx", 0.);
    ("dy", "dy", 0.);
    ("sx", "sx", 1.);
    ("sy", "sy", 1.);
    ("decay", "fDecay", 0.98);
    ("wave_a", "fWaveAlpha", 0.8);
    ("wave_r", "wave_r", 1.);
    ("wave_g", "wave_g", 1.);
    ("wave_b", "wave_b", 1.);
    ("wave_x", "wave_x", 0.5);
    ("wave_y", "wave_y", 0.5);
    ("wave_mystery", "fWaveParam", 0.);
    ("wave_mode", "nWaveMode", 0.);
    ("wave_usedots", "bWaveDots", 0.);
    ("wave_thick", "bWaveThick", 0.);
    ("wave_additive", "bAdditiveWaves", 0.);
    ("wave_brighten", "bMaximizeWaveColor", 1.);
    ("ob_size", "ob_size", 0.01);
    ("ob_r", "ob_r", 0.);
    ("ob_g", "ob_g", 0.);
    ("ob_b", "ob_b", 0.);
    ("ob_a", "ob_a", 0.);
    ("ib_size", "ib_size", 0.01);
    ("ib_r", "ib_r", 0.25);
    ("ib_g", "ib_g", 0.25);
    ("ib_b", "ib_b", 0.25);
    ("ib_a", "ib_a", 0.);
    ("mv_x", "nMotionVectorsX", 12.);
    ("mv_y", "nMotionVectorsY", 9.);
    ("mv_dx", "mv_dx", 0.);
    ("mv_dy", "mv_dy", 0.);
    ("mv_l", "mv_l", 0.9);
    ("mv_r", "mv_r", 1.);
    ("mv_g", "mv_g", 1.);
    ("mv_b", "mv_b", 1.);
    ("echo_zoom", "fVideoEchoZoom", 2.);
    ("echo_alpha", "fVideoEchoAlpha", 0.);
    ("echo_orient", "nVideoEchoOrientation", 0.);
    ("darken_center", "bDarkenCenter", 0.);
    ("gamma", "fGammaAdj", 2.);
    ("wrap", "bTexWrap", 1.);
    ("invert", "bInvert", 0.);
    ("brighten", "bBrighten", 0.);
    ("darken", "bDarken", 0.);
    ("solarize", "bSolarize", 0.);
  ]

let wave_numbers =
  [ ("r", 1.); ("g", 1.); ("b", 1.); ("a", 1.); ("samples", 512.) ]

let shape_numbers =
  [
    ("x", "x", 0.5);
    ("y", "y", 0.5);
    ("rad", "rad", 0.1);
    ("ang", "ang", 0.);
    ("tex_zoom", "tex_zoom", 1.);
    ("tex_ang", "tex_ang", 0.);
    ("sides", "sides", 4.);
    ("additive", "additive", 0.);
    ("textured", "textured", 0.);
    ("num_inst", "num_inst", 1.);
    ("thick", "thickOutline", 0.);
    ("r", "r", 1.);
    ("g", "g", 0.);
    ("b", "b", 0.);
    ("a", "a", 1.);
    ("r2", "r2", 0.);
    ("g2", "g2", 1.);
    ("b2", "b2", 0.);
    ("a2", "a2", 0.);
    ("border_r", "border_r", 1.);
    ("border_g", "border_g", 1.);
    ("border_b", "border_b", 1.);
    ("border_a", "border_a", 0.1);
  ]

(* How long MilkDrop shows a preset, which some tell how far through they
   are by. *)
let shown_for = 25.
let samples = 576
let most_waves = 4
let most_shapes = 4
let most_instances = 1024

let to_int x =
  if Float.is_finite x then Float.to_int (Float.max (-1e9) (Float.min 1e9 x))
  else 0

let is_on x = to_int x <> 0
let limited low high x = Float.max low (Float.min high x)

(* A colour's part past 1 starts again from 0, as in MilkDrop, whose presets
   rely on it. *)
let byte x = Float.of_int (to_int (x *. 255.) land 255) /. 255.

let color r g b : Surface.color =
  { red = byte r; green = byte g; blue = byte b }

let set_all variables values =
  Array.iteri (fun i v -> Formula.set v values.(i)) variables

let get_all variables = Array.map Formula.get variables
let variables scope names = Array.map (Formula.variable scope) names

let compiled scope text =
  Result.value (Formula.compile scope text) ~default:Formula.nothing

(* Gives each variable its number. *)
let numbered scope numbers =
  let numbers =
    List.map
      (fun (name, number) -> (Formula.variable scope name, number))
      numbers
  in
  fun () -> List.iter (fun (v, number) -> Formula.set v number) numbers

(* Drawn again a pixel on, and on, a line or a dot is thicker. *)
let thick = [ (0., 0.); (1., 0.); (1., 1.); (0., 1.) ]
let thin = [ (0., 0.) ]

(* From -1 to 1 across and down to pixels. *)
let on_screen frame (x, y) =
  ((x +. 1.) /. 2. *. frame.width, (y +. 1.) /. 2. *. frame.height)

type point = { at : float * float; paint : Surface.paint }

(* With a point more between each two, on a curve through them. *)
let smoothed points =
  let count = Array.length points in
  let last = count - 1 in
  Array.init
    (Int.max count ((2 * count) - 1))
    (fun i ->
      let here = points.(i / 2) in
      if i mod 2 = 0 then here
      else
        let part (x, y) weight = (x *. weight, y *. weight) in
        let sum (a, b) (c, d) = (a +. c, b +. d) in
        let at j = points.(Int.max 0 (Int.min last j)).at in
        let j = i / 2 in
        let outer = sum (at (j - 1)) (at (j + 2)) in
        let inner = sum (at j) (at (j + 1)) in
        { here with at = sum (part inner 0.575) (part outer (-0.075)) })

let draw_points surface points ~dots ~passes =
  List.iter
    (fun (dx, dy) ->
      let moved (x, y) = (x +. dx, y +. dy) in
      if dots then
        Array.iter
          (fun { at; paint } ->
            let x, y = moved at in
            Surface.dot surface paint x y)
          points
      else
        for i = 0 to Array.length points - 2 do
          let { at; paint } = points.(i) in
          Surface.line surface paint (moved at) (moved points.(i + 1).at)
        done)
    passes

(* A wave or a shape of the preset's own has variables of its own, set anew
   each frame; its t1 to t8 to what its first program left in them. *)
type part = { scope : Formula.scope; load : frame -> unit }

let part machine ~numbers ~first (frame : frame) =
  let scope = Formula.scope machine in
  let heard = variables scope heard_names in
  let q = variables scope q_names in
  let t = variables scope t_names in
  let numbers = numbered scope numbers in
  let load (frame : frame) =
    numbers ();
    set_all heard frame.heard;
    set_all q frame.q
  in
  load frame;
  Formula.run (compiled scope first);
  let kept = get_all t in
  {
    scope;
    load =
      (fun frame ->
        load frame;
        set_all t kept);
  }

let spectrum_of heard =
  if Array.length heard <> Player.Spectrum.window then [||]
  else
    Array.mapi
      (fun i loud ->
        let up = Float.of_int (512 - Int.min 511 i) /. 512. in
        (* MilkDrop's own scale, quieter for the low pitches. *)
        128. *. 144. *. loud *. -0.02 *. Float.log up)
      (Player.Spectrum.magnitudes heard)

let nearest values i =
  let count = Array.length values in
  if count = 0 then 0. else values.(Int.max 0 (Int.min (count - 1) i))

let custom_wave machine preset start i =
  let key name = Printf.sprintf "wavecode_%d_%s" i name in
  let number name default = Preset.number preset (key name) ~default in
  let flag name = Preset.flag preset (key name) ~default:false in
  let code name = Preset.code preset (Printf.sprintf "wave_%d_%s" i name) in
  if not (flag "enabled") then None
  else
    let { scope; load } =
      part machine start
        ~numbers:
          (List.map
             (fun (name, default) -> (name, number name default))
             wave_numbers)
        ~first:(code "init")
    in
    let each_frame = compiled scope (code "per_frame") in
    let colors = variables scope [| "r"; "g"; "b"; "a" |] in
    let count = Formula.variable scope "samples" in
    let q = variables scope q_names and t = variables scope t_names in
    let own = Formula.scope machine in
    let each_point = compiled own (code "per_point") in
    let own_heard = variables own heard_names in
    let own_q = variables own q_names and own_t = variables own t_names in
    let own_colors = variables own [| "r"; "g"; "b"; "a" |] in
    let v name = Formula.variable own name in
    let sample = v "sample" and value1 = v "value1" and value2 = v "value2" in
    let x = v "x" and y = v "y" in
    let spectrum = flag "bSpectrum" and dots = flag "bUseDots" in
    let over = not (flag "bAdditive") in
    let passes = if flag "bDrawThick" then thick else thin in
    let apart = to_int (number "sep" 0.) in
    let scale =
      (if spectrum then 0.15 else 0.004 *. 128.)
      *. number "scaling" 1.
      *. Preset.number preset "fWaveScale" ~default:1.
    in
    let kept = Float.sqrt (limited 0. 1. (number "smoothing" 0.5 *. 0.98)) in
    Some
      (fun frame ~strength surface ->
        load frame;
        Formula.run each_frame;
        let count = Int.min 512 (to_int (Formula.get count)) in
        if count >= if dots then 1 else 2 then (
          let left, right =
            if spectrum then Lazy.force frame.spectrum
            else (frame.left, frame.right)
          in
          let most = if spectrum then 512 else 480 in
          let channel values side =
            let first =
              if spectrum then 0 else ((most - count) / 2) + (side * apart / 2)
            in
            let step =
              if spectrum then Float.of_int (most - apart) /. Float.of_int count
              else 1.
            in
            let out =
              Array.init count (fun j ->
                  nearest values (first + to_int (Float.of_int j *. step)))
            in
            (* Forwards, then back, so that neither end lags. *)
            for j = 1 to count - 1 do
              out.(j) <- (out.(j) *. (1. -. kept)) +. (out.(j - 1) *. kept)
            done;
            for j = count - 2 downto 0 do
              out.(j) <- (out.(j) *. (1. -. kept)) +. (out.(j + 1) *. kept)
            done;
            Array.map (fun value -> value *. scale) out
          in
          let left = channel left (-1) and right = channel right 1 in
          set_all own_heard frame.heard;
          set_all own_q (get_all q);
          set_all own_t (get_all t);
          let colors = get_all colors in
          let points =
            Array.init count (fun j ->
                Formula.set sample
                  (Float.of_int j /. Float.of_int (Int.max 1 (count - 1)));
                Formula.set value1 left.(j);
                Formula.set value2 right.(j);
                Formula.set x (0.5 +. left.(j));
                Formula.set y (0.5 +. right.(j));
                set_all own_colors colors;
                Formula.run each_point;
                let c i = Formula.get own_colors.(i) in
                {
                  at =
                    on_screen frame
                      ( ((Formula.get x *. 2.) -. 1.) /. frame.aspect_x,
                        (1. -. (Formula.get y *. 2.)) /. frame.aspect_y );
                  paint =
                    {
                      color = color (c 0) (c 1) (c 2);
                      alpha = byte (c 3) *. strength;
                      over;
                    };
                })
          in
          draw_points surface
            (if dots then points else smoothed points)
            ~dots ~passes))

let custom_shape machine preset start i =
  let key name = Printf.sprintf "shapecode_%d_%s" i name in
  let number name default = Preset.number preset (key name) ~default in
  let code name = Preset.code preset (Printf.sprintf "shape_%d_%s" i name) in
  if not (Preset.flag preset (key "enabled") ~default:false) then None
  else
    let { scope; load } =
      part machine start
        ~numbers:
          (List.map
             (fun (name, file, default) -> (name, number file default))
             shape_numbers)
        ~first:(code "init")
    in
    let each_frame = compiled scope (code "per_frame") in
    let v name = Formula.variable scope name in
    let instance = v "instance" in
    let instances =
      Int.max 0 (Int.min most_instances (to_int (number "num_inst" 1.)))
    in
    let x = v "x" and y = v "y" and rad = v "rad" and ang = v "ang" in
    let tex_zoom = v "tex_zoom" and tex_ang = v "tex_ang" in
    let sides = v "sides" and additive = v "additive" in
    let textured = v "textured" and outlined = v "thick" in
    let r = v "r" and g = v "g" and b = v "b" and a = v "a" in
    let r2 = v "r2" and g2 = v "g2" and b2 = v "b2" and a2 = v "a2" in
    let border_r = v "border_r" and border_g = v "border_g" in
    let border_b = v "border_b" and border_a = v "border_a" in
    let get = Formula.get in
    Some
      (fun frame ~strength surface ->
        for nth = 0 to instances - 1 do
          load frame;
          Formula.set instance (Float.of_int nth);
          Formula.run each_frame;
          let sides = Int.max 3 (Int.min 100 (to_int (get sides))) in
          let over = not (is_on (get additive)) in
          let cx = (get x *. 2.) -. 1. and cy = 1. -. (get y *. 2.) in
          let vertex ~at ~color ~alpha ~u ~v : Surface.vertex =
            let x, y = on_screen frame at in
            { x; y; color; alpha = byte alpha *. strength; u; v }
          in
          let middle =
            vertex ~at:(cx, cy)
              ~color:(color (get r) (get g) (get b))
              ~alpha:(get a) ~u:0.5 ~v:0.5
          in
          let edge = color (get r2) (get g2) (get b2) in
          let around =
            Array.init sides (fun j ->
                let t =
                  (Float.of_int j /. Float.of_int sides *. 2. *. Float.pi)
                  +. (Float.pi /. 4.)
                in
                let angle = t +. get ang and tex = t +. get tex_ang in
                vertex
                  ~at:
                    ( cx +. (get rad *. Float.cos angle *. frame.aspect_y),
                      cy +. (get rad *. Float.sin angle) )
                  ~color:edge ~alpha:(get a2)
                  ~u:
                    (0.5
                    +. (0.5 *. Float.cos tex /. get tex_zoom *. frame.aspect_y)
                    )
                  ~v:(0.5 +. (0.5 *. Float.sin tex /. get tex_zoom)))
          in
          let cover : Surface.cover =
            if is_on (get textured) then Textured { wrap = frame.wrap }
            else Plain
          in
          Surface.fan surface ~over ~cover middle around;
          if Float.compare (get border_a) 0. > 0 then
            let paint : Surface.paint =
              {
                color = color (get border_r) (get border_g) (get border_b);
                alpha = byte (get border_a) *. strength;
                over;
              }
            in
            let points =
              Array.init (sides + 1) (fun j ->
                  let (p : Surface.vertex) = around.(j mod sides) in
                  { at = (p.x, p.y); paint })
            in
            draw_points surface points ~dots:false
              ~passes:(if is_on (get outlined) then thick else thin)
        done)

(* The wave MilkDrop draws in every preset, eight ways. Its points are from -1
   to 1 across and up; two lines of them, or one. *)

type wave = { mode : int; x : float; y : float; mystery : float; alpha : float }

let wave_lines frame { mode; x; y; mystery; _ } =
  let l i = nearest frame.left i and r i = nearest frame.right i in
  let mystery =
    if (mode = 0 || mode = 1 || mode = 4) && Float.abs mystery > 1. then
      let part = (mystery *. 0.5) +. 0.5 in
      ((part -. Float.floor part) *. 2.) -. 1.
    else mystery
  in
  let whole = 480 in
  let narrow = Int.max 2 (to_int (frame.width /. 3.)) in
  let turned radius angle =
    ( (radius *. Float.cos angle *. frame.aspect_y) +. x,
      (radius *. Float.sin angle *. frame.aspect_x) +. y )
  in
  match mode with
  | 0 ->
      let count = whole / 2 in
      let first = (whole - count) / 2 in
      let points =
        Array.init count (fun i ->
            let radius at = 0.5 +. (0.4 *. r at) +. mystery in
            let part = Float.of_int i /. (Float.of_int count *. 0.1) in
            let near = radius (i + first) in
            let radius =
              if part >= 1. then near
              else
                let mix = 0.5 -. (0.5 *. Float.cos (part *. Float.pi)) in
                (radius (i + count + first) *. (1. -. mix)) +. (near *. mix)
            in
            turned radius
              ((Float.of_int i /. Float.of_int (count - 1) *. 6.28)
              +. (frame.time *. 0.2)))
      in
      [ Array.append points (Array.sub points 0 1) ]
  | 1 ->
      [
        Array.init (whole / 2) (fun i ->
            turned
              (0.53 +. (0.43 *. r i) +. mystery)
              ((l (i + 32) *. 1.57) +. (frame.time *. 2.3)));
      ]
  | 2 | 3 ->
      [
        Array.init whole (fun i ->
            ((r i *. frame.aspect_y) +. x, (l (i + 32) *. frame.aspect_x) +. y));
      ]
  | 4 ->
      let count = Int.min whole narrow in
      let first = (whole - count) / 2 in
      let held = 0.45 +. (0.5 *. ((mystery *. 0.5) +. 0.5)) in
      let points =
        Array.init count (fun i ->
            ( -1.
              +. (2. *. Float.of_int i /. Float.of_int count)
              +. x
              +. (r (i + 25 + first) *. 0.44),
              (l (i + first) *. 0.47) +. y ))
      in
      (* It keeps going the way it goes. *)
      for i = 2 to count - 1 do
        let on part =
          (part points.(i) *. (1. -. held))
          +. (held *. ((part points.(i - 1) *. 2.) -. part points.(i - 2)))
        in
        points.(i) <- (on fst, on snd)
      done;
      [ points ]
  | 5 ->
      let c = Float.cos (frame.time *. 0.3)
      and s = Float.sin (frame.time *. 0.3) in
      [
        Array.init whole (fun i ->
            let x0 = (r i *. l (i + 32)) +. (l i *. r (i + 32)) in
            let y0 = (r i *. r i) -. (l (i + 32) *. l (i + 32)) in
            ( (((x0 *. c) -. (y0 *. s)) *. frame.aspect_y) +. x,
              (((x0 *. s) +. (y0 *. c)) *. frame.aspect_x) +. y ));
      ]
  | _ ->
      (* A line across at an angle, as far as a little past the edges. *)
      let count = Int.min (whole / 2) narrow in
      let first = (whole - count) / 2 in
      let angle = 1.57 *. mystery in
      let dx = Float.cos angle and dy = Float.sin angle in
      let mx = x *. Float.cos (angle +. 1.57)
      and my = x *. Float.sin (angle +. 1.57) in
      let far =
        let reach along =
          if Float.abs along < 0.001 then 3. else 1.1 /. Float.abs along
        in
        Float.min 3. (Float.min (reach dx) (reach dy) +. Float.abs x)
      in
      let line value aside =
        Array.init count (fun i ->
            let along =
              ((2. *. Float.of_int i /. Float.of_int count) -. 1.) *. far
            in
            let out = (0.25 *. value (i + first)) +. aside in
            ( mx +. (dx *. along) -. (dy *. out),
              my +. (dy *. along) +. (dx *. out) ))
      in
      if mode = 6 then [ line l 0. ]
      else
        let aside = ((y *. 0.5) +. 0.5) *. ((y *. 0.5) +. 0.5) in
        [ line l aside; line r (-.aside) ]

let border frame surface ~outer ~inner (paint : Surface.paint) =
  let w = frame.width and h = frame.height in
  let near size r = (1. -. r) /. 2. *. size
  and far size r = (1. +. r) /. 2. *. size in
  let box a b = Surface.rectangle surface paint a b in
  let x0 = near w outer and x1 = near w inner in
  let x2 = far w inner and x3 = far w outer in
  let y0 = near h outer and y1 = near h inner in
  let y2 = far h inner and y3 = far h outer in
  box (x0, y0) (x3, y1);
  box (x0, y2) (x3, y3);
  box (x0, y1) (x1, y2);
  box (x2, y1) (x3, y2)

(* Where each corner of the grid is taken from. *)
let corners frame ~warp_time ~warp_scale ~at =
  let f0 = 11.68 +. (4. *. Float.cos ((warp_time *. 1.413) +. 10.)) in
  let f1 = 8.77 +. (3. *. Float.cos ((warp_time *. 1.113) +. 7.)) in
  let f2 = 10.54 +. (3. *. Float.cos ((warp_time *. 1.233) +. 3.)) in
  let f3 = 11.49 +. (4. *. Float.cos ((warp_time *. 0.933) +. 5.)) in
  Surface.corners (fun across down ->
      let x = (2. *. across) -. 1. and y = 1. -. (2. *. down) in
      let ax = x *. frame.aspect_x and ay = y *. frame.aspect_y in
      let rad = Float.hypot ax ay in
      let ang = if rad < 0.001 then 0. else Float.atan2 ay ax in
      at
        ~x:((ax *. 0.5) +. 0.5)
        ~y:(0.5 -. (ay *. 0.5))
        ~rad ~ang
        (fun ~zoom ~zoomexp ~rot ~warp ~cx ~cy ~dx ~dy ~sx ~sy ->
          let zoom = Float.pow zoom (Float.pow zoomexp ((rad *. 2.) -. 1.)) in
          let u = (ax *. 0.5 /. zoom) +. 0.5
          and v = (-.ay *. 0.5 /. zoom) +. 0.5 in
          let u = ((u -. cx) /. sx) +. cx and v = ((v -. cy) /. sy) +. cy in
          let warp = warp *. 0.0035 in
          let u =
            u
            +. warp
               *. (Float.sin
                     ((warp_time *. 0.333)
                     +. (warp_scale *. ((x *. f0) -. (y *. f3))))
                  +. Float.cos
                       ((warp_time *. 0.753)
                       -. (warp_scale *. ((x *. f1) -. (y *. f2)))))
          and v =
            v
            +. warp
               *. (Float.cos
                     ((warp_time *. 0.375)
                     -. (warp_scale *. ((x *. f2) +. (y *. f1))))
                  +. Float.sin
                       ((warp_time *. 0.825)
                       +. (warp_scale *. ((x *. f0) +. (y *. f3)))))
          in
          let u = u -. cx and v = v -. cy in
          let c = Float.cos rot and s = Float.sin rot in
          let u' = (u *. c) -. (v *. s) +. cx -. dx
          and v' = (u *. s) +. (v *. c) +. cy -. dy in
          ( ((u' -. 0.5) /. frame.aspect_x) +. 0.5,
            ((v' -. 0.5) /. frame.aspect_y) +. 0.5 )))

(* Where a place, from 0 to 1 across and down, is taken from. *)
let between_corners corners x y =
  let columns = Surface.columns and rows = Surface.rows in
  let x = x *. Float.of_int columns and y = y *. Float.of_int rows in
  let column = Int.max 0 (Int.min (columns - 1) (to_int x)) in
  let row = Int.max 0 (Int.min (rows - 1) (to_int y)) in
  let right = x -. Float.of_int column and down = y -. Float.of_int row in
  let part dx dy =
    let u, v = corners.(((row + dy) * (columns + 1)) + column + dx) in
    let weight =
      (if dx = 0 then 1. -. right else right)
      *. if dy = 0 then 1. -. down else down
    in
    (u *. weight, v *. weight)
  in
  List.fold_left
    (fun (u, v) (u', v') -> (u +. u', v +. v'))
    (0., 0.)
    [ part 0 0; part 1 0; part 0 1; part 1 1 ]

let make ~seed preset =
  let machine = Formula.machine ~seed in
  let random = Random.State.make [| seed |] in
  let number name default = Preset.number preset name ~default in
  let scope = Formula.scope machine in
  let v name = Formula.variable scope name in
  let numbers =
    numbered scope
      (List.map
         (fun (name, file, default) -> (name, number file default))
         frame_numbers)
  in
  let mv_a =
    number "mv_a"
      (if Preset.flag preset "bMotionVectorsOn" ~default:false then 1. else 0.)
  in
  let heard = variables scope heard_names in
  let q = variables scope q_names in
  let sizes =
    [| "meshx"; "meshy"; "pixelsx"; "pixelsy"; "aspectx"; "aspecty" |]
  in
  let sized = variables scope sizes in
  let monitor = v "monitor" in
  let each_frame = compiled scope (Preset.code preset "per_frame_") in
  (* What each corner's program reads, then what it may change. *)
  let own = Formula.scope machine in
  let own_heard = variables own heard_names in
  let own_q = variables own q_names in
  let own_sized = variables own sizes in
  let moves =
    [| "zoom"; "zoomexp"; "rot"; "warp"; "cx"; "cy"; "dx"; "dy"; "sx"; "sy" |]
  in
  let own_moves = variables own moves and moves = variables scope moves in
  let places = variables own [| "x"; "y"; "rad"; "ang" |] in
  let corner_code = Preset.code preset "per_pixel_" in
  let each_corner = compiled own corner_code in
  let has_corners = not (String.equal (String.trim corner_code) "") in
  let sizes width height frame =
    [|
      Float.of_int Surface.columns;
      Float.of_int Surface.rows;
      width;
      height;
      1. /. frame.aspect_x;
      1. /. frame.aspect_y;
    |]
  in
  let chance = Array.init 3 (fun _ -> Random.State.float random 64.) in
  let wave_scale = number "fWaveScale" 1. in
  let wave_smoothing = limited 0. 0.99 (number "fWaveSmoothing" 0.75) in
  let by_volume = Preset.flag preset "bModWaveAlphaByVolume" ~default:false in
  let quiet = number "fModWaveAlphaStart" 0.75 in
  let loud = number "fModWaveAlphaEnd" 0.95 in
  let shade = number "fShader" 0. in
  let warp_speed = number "fWarpAnimSpeed" 1. in
  let warp_scale = 1. /. number "fWarpScale" 1. in
  let time = ref 0. and count = ref 0 in
  let frame_of (moment : Moment.t) ~width ~height =
    let seconds = Mtime.Span.to_float_ns moment.elapsed *. 1e-9 in
    time := !time +. limited 0. 1. seconds;
    incr count;
    let now = Levels.now moment.levels
    and smooth = Levels.smooth moment.levels in
    let width = Float.of_int width and height = Float.of_int height in
    {
      time = !time;
      heard =
        [|
          !time;
          limited 10. 120. (1. /. Float.max 0.001 seconds);
          Float.of_int !count;
          Float.rem (!time /. shown_for) 1.;
          now.bass;
          now.middle;
          now.treble;
          smooth.bass;
          smooth.middle;
          smooth.treble;
        |];
      q = [||];
      left = moment.left;
      right = moment.right;
      spectrum = lazy (spectrum_of moment.left, spectrum_of moment.right);
      width;
      height;
      aspect_x = (if height > width then width /. height else 1.);
      aspect_y = (if width > height then height /. width else 1.);
      wrap = true;
    }
  in
  let load frame =
    numbers ();
    Formula.set (v "mv_a") mv_a;
    set_all heard frame.heard;
    set_all sized (sizes frame.width frame.height frame)
  in
  (* The first programs run before the first frame, and are heard nothing. *)
  let silence : Moment.t =
    {
      elapsed = Mtime.Span.zero;
      levels = Levels.start;
      left = [||];
      right = [||];
      loudness = [||];
    }
  in
  let start = frame_of silence ~width:480 ~height:300 in
  count := 0;
  load start;
  Formula.run (compiled scope (Preset.code preset "per_frame_init_"));
  let first_q = get_all q in
  let start = { start with q = first_q } in
  let some_of count each = List.filter_map each (List.init count Fun.id) in
  let waves = some_of most_waves (custom_wave machine preset start) in
  let shapes = some_of most_shapes (custom_shape machine preset start) in
  let own_look moment ~width ~height : Look.t =
    Formula.rest machine;
    let frame = frame_of moment ~width ~height in
    let seen = Formula.get monitor in
    load frame;
    Formula.set monitor seen;
    set_all q first_q;
    Formula.run each_frame;
    let get name = Formula.get (v name) in
    let frame = { frame with q = get_all q; wrap = get "wrap" > 0.5 } in
    let corners =
      let moved = get_all moves in
      set_all own_heard frame.heard;
      set_all own_q frame.q;
      set_all own_sized (sizes frame.width frame.height frame);
      corners frame ~warp_time:(frame.time *. warp_speed) ~warp_scale
        ~at:(fun ~x ~y ~rad ~ang place ->
          let m =
            if has_corners then (
              set_all places [| x; y; rad; ang |];
              set_all own_moves moved;
              Formula.run each_corner;
              get_all own_moves)
            else moved
          in
          place ~zoom:m.(0) ~zoomexp:m.(1) ~rot:m.(2) ~warp:m.(3) ~cx:m.(4)
            ~cy:m.(5) ~dx:m.(6) ~dy:m.(7) ~sx:m.(8) ~sy:m.(9))
    in
    let paint r g b a : Surface.paint =
      {
        color = color (get r) (get g) (get b);
        alpha = byte (get a);
        over = true;
      }
    in
    let vectors = paint "mv_r" "mv_g" "mv_b" "mv_a" in
    let vectors_shown = get "mv_a" >= 0.001 in
    let mv_x = get "mv_x" and mv_y = get "mv_y" in
    let mv_dx = get "mv_dx" and mv_dy = get "mv_dy" and mv_l = get "mv_l" in
    let before ~strength surface =
      if vectors_shown then
        let across = Int.min 64 (to_int mv_x)
        and down = Int.min 48 (to_int mv_y) in
        let place i count whole =
          (Float.of_int i +. 0.25)
          /. (Float.of_int count
             +. limited 0. 1. (whole -. Float.of_int count)
             -. 0.75)
        in
        let paint = { vectors with alpha = vectors.alpha *. strength } in
        let inside x = x > 0.0001 && x < 0.9999 in
        for j = 0 to down - 1 do
          let y = 1. -. (place j down mv_y -. mv_dy) in
          for i = 0 to across - 1 do
            let x = place i across mv_x +. mv_dx in
            if inside x && inside y then
              let u, v = between_corners corners x y in
              let dx = (u -. x) *. mv_l and dy = (v -. y) *. mv_l in
              let long = Float.hypot dx dy and least = 1. /. frame.width in
              let dx, dy =
                if long > least then (dx, dy)
                else if long > 1e-8 then
                  (dx *. least /. long, dy *. least /. long)
                else (least, least)
              in
              let at x y = (x *. frame.width, y *. frame.height) in
              Surface.line surface paint (at x y) (at (x +. dx) (y +. dy))
          done
        done
    in
    let wave =
      let mode = ((to_int (get "wave_mode") mod 8) + 8) mod 8 in
      let a = get "wave_a" in
      let treble = frame.heard.(6) in
      let alpha =
        match mode with
        | 1 -> a *. 1.25
        | 2 | 5 -> a *. 0.09
        | 3 -> 0.195 *. treble *. treble
        | _ -> a
      in
      let alpha =
        if by_volume then
          let volume =
            (frame.heard.(4) +. frame.heard.(5) +. frame.heard.(6)) /. 3.
          in
          alpha *. (volume -. quiet) /. (loud -. quiet)
        else alpha
      in
      {
        mode;
        x = (get "wave_x" *. 2.) -. 1.;
        y = (get "wave_y" *. 2.) -. 1.;
        mystery = get "wave_mystery";
        alpha = (if Float.is_nan alpha then 0. else limited 0. 1. alpha);
      }
    in
    let wave_color : Surface.color =
      let part name =
        let x = get name in
        if Float.is_nan x then 0. else limited 0. 1. x
      in
      let red = part "wave_r"
      and green = part "wave_g"
      and blue = part "wave_b" in
      let most = Float.max red (Float.max green blue) in
      if is_on (get "wave_brighten") && most > 0.01 then
        { red = red /. most; green = green /. most; blue = blue /. most }
      else { red; green; blue }
    in
    let wave_over = not (is_on (get "wave_additive")) in
    let dots = is_on (get "wave_usedots") in
    let passes =
      if (is_on (get "wave_thick") || dots) && frame.width >= 512. then thick
      else thin
    in
    let channel heard =
      let out = Array.init samples (fun i -> nearest heard i *. wave_scale) in
      for i = 1 to samples - 1 do
        out.(i) <-
          (out.(i) *. (1. -. wave_smoothing)) +. (out.(i - 1) *. wave_smoothing)
      done;
      out
    in
    let waved =
      { frame with left = channel frame.left; right = channel frame.right }
    in
    let darkened = is_on (get "darken_center") in
    let outer = paint "ob_r" "ob_g" "ob_b" "ob_a" in
    let inner = paint "ib_r" "ib_g" "ib_b" "ib_a" in
    let ob_size = get "ob_size" and ib_size = get "ib_size" in
    let draw ~strength surface =
      List.iter (fun shape -> shape frame ~strength surface) shapes;
      List.iter (fun wave -> wave frame ~strength surface) waves;
      if wave.alpha >= 0.004 then
        List.iter
          (fun line ->
            let points =
              Array.map
                (fun (x, y) ->
                  {
                    at = on_screen frame (x, -.y);
                    paint =
                      {
                        color = wave_color;
                        alpha = wave.alpha *. strength;
                        over = wave_over;
                      };
                  })
                line
            in
            draw_points surface (smoothed points) ~dots ~passes)
          (wave_lines waved wave);
      (if darkened then
         let vertex dx dy alpha : Surface.vertex =
           let x, y =
             on_screen frame (dx *. 0.05 *. frame.aspect_y, dy *. 0.05)
           in
           {
             x;
             y;
             color = { red = 0.; green = 0.; blue = 0. };
             alpha = alpha *. strength;
             u = 0.;
             v = 0.;
           }
         in
         Surface.fan surface ~over:true ~cover:Plain
           (vertex 0. 0. (3. /. 32.))
           [|
             vertex (-1.) 0. 0.;
             vertex 0. (-1.) 0.;
             vertex 1. 0. 0.;
             vertex 0. 1. 0.;
           |]);
      let frame_around (paint : Surface.paint) ~outer ~inner =
        if paint.alpha > 0.001 then
          border frame surface ~outer ~inner
            { paint with alpha = paint.alpha *. strength }
      in
      frame_around outer ~outer:1. ~inner:(1. -. ob_size);
      frame_around inner ~outer:(1. -. ob_size) ~inner:(1. -. ob_size -. ib_size)
    in
    let tints =
      if shade <= 0.001 then None
      else
        let corner i =
          let i = Float.of_int i in
          let t = frame.time *. 30. in
          let part speed start by k =
            0.6
            +. 0.3
               *. Float.sin ((t *. speed) +. start +. (i *. by) +. chance.(k))
          in
          let red = part 0.0143 3. 21. 0 and green = part 0.0107 1. 13. 1 in
          let blue = part 0.0129 6. 9. 2 in
          let most = Float.max red (Float.max green blue) in
          let shaded x =
            1. -. shade +. (shade *. (0.5 +. (0.5 *. x /. most)))
          in
          ({ red = shaded red; green = shaded green; blue = shaded blue }
            : Surface.color)
        in
        Some (corner 2, corner 3, corner 0, corner 1)
    in
    let turned = ((to_int (get "echo_orient") mod 4) + 4) mod 4 in
    let decay = limited 0. 1. (get "decay") in
    {
      corners;
      wrap = frame.wrap;
      fade = { red = decay; green = decay; blue = decay };
      before;
      draw;
      finish =
        {
          echo = limited 0. 1. (get "echo_alpha");
          echo_zoom = get "echo_zoom";
          mirrored = turned land 1 = 1;
          upside_down = turned >= 2;
          gain = limited 0. 8. (get "gamma");
          tints;
          brighten = is_on (get "brighten");
          darken = is_on (get "darken");
          solarize = is_on (get "solarize");
          invert = is_on (get "invert");
        };
    }
  in
  { next = own_look }

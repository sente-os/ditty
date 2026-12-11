(* A pixel is an integer with twenty bits for each colour, so that one
   multiplication does all three. *)
type t = {
  width : int;
  height : int;
  mutable pixels : int array;
  mutable spare : int array; (* Where the next frame is made. *)
}

type color = { red : float; green : float; blue : float }

let lane = 20
let spread red green blue = (red lsl (2 * lane)) lor (green lsl lane) lor blue
let whole = spread 255 255 255
let over = spread 256 256 256
let byte part = Float.to_int (255. *. Float.max 0. (Float.min 1. part))

let black ~width ~height =
  if width <= 0 || height <= 0 then invalid_arg "Surface.black: no pixels";
  {
    width;
    height;
    pixels = Array.make (width * height) 0;
    spare = Array.make (width * height) 0;
  }

let width t = t.width
let height t = t.height
let columns = 48
let rows = 30

let corners f =
  Array.init
    ((columns + 1) * (rows + 1))
    (fun i ->
      f
        (Float.of_int (i mod (columns + 1)) /. Float.of_int columns)
        (Float.of_int (i / (columns + 1)) /. Float.of_int rows))

(* A place in pixels, in 65536ths. *)
let fixed part size =
  let part = if Float.is_finite part then part else 0. in
  Float.to_int
    (Float.max (-64.) (Float.min 64. part) *. Float.of_int size *. 65536.)

let around x size =
  if x >= 0 && x < size then x else ((x mod size) + size) mod size

let half = spread 128 128 128

(* Of a picture, at a place in 65536ths of a pixel, between the four pixels
   there: around its edges, or no further than them. *)
let sample pixels width height wrap u v =
  let u = if wrap then u else Int.max 0 (Int.min ((width - 1) lsl 16) u) in
  let v = if wrap then v else Int.max 0 (Int.min ((height - 1) lsl 16) v) in
  let x = around (u asr 16) width and y = around (v asr 16) height in
  let x' = if x + 1 = width then if wrap then 0 else x else x + 1 in
  let y' = if y + 1 = height then if wrap then 0 else y else y + 1 in
  (* In 64ths: 255 times 64 times 64 just fits in a lane. *)
  let right = (u lsr 10) land 63 and down = (v lsr 10) land 63 in
  let left = 64 - right and up = 64 - down in
  let top = y * width and foot = y' * width in
  let sum =
    (pixels.(top + x) * (left * up))
    + (pixels.(top + x') * (right * up))
    + (pixels.(foot + x) * (left * down))
    + (pixels.(foot + x') * (right * down))
  in
  ((sum + (half lsl 4)) lsr 12) land whole

let warp t corners ~wrap ~fade =
  if Array.length corners <> (columns + 1) * (rows + 1) then
    invalid_arg "Surface.warp: not the grid's corners";
  let { width; height; pixels; spare = out } = t in
  let us = Array.map (fun (u, _) -> fixed u width) corners in
  let vs = Array.map (fun (_, v) -> fixed v height) corners in
  let red = byte fade.red + 1
  and green = byte fade.green + 1
  and blue = byte fade.blue + 1 in
  let even = red = green && green = blue in
  for row = 0 to rows - 1 do
    let y0 = row * height / rows and y1 = (row + 1) * height / rows in
    for column = 0 to columns - 1 do
      let x0 = column * width / columns
      and x1 = (column + 1) * width / columns in
      let wide = x1 - x0 and high = y1 - y0 in
      let at = (row * (columns + 1)) + column in
      let below = at + columns + 1 in
      for y = y0 to y1 - 1 do
        let down = y - y0 in
        let between a b = a + ((b - a) * down / high) in
        let u0 = between us.(at) us.(below)
        and v0 = between vs.(at) vs.(below) in
        let u1 = between us.(at + 1) us.(below + 1)
        and v1 = between vs.(at + 1) vs.(below + 1) in
        (* A cell narrower than a pixel has none. *)
        let du = (u1 - u0) / Int.max 1 wide
        and dv = (v1 - v0) / Int.max 1 wide in
        let start = y * width in
        for x = x0 to x1 - 1 do
          let along = x - x0 in
          let c =
            sample pixels width height wrap
              (u0 + (du * along))
              (v0 + (dv * along))
          in
          out.(start + x) <-
            (if even then (((c * red) + half) lsr 8) land whole
             else
               let r = (c lsr (2 * lane)) * red
               and g = (c lsr lane) land 255 * green
               and b = c land 255 * blue in
               spread ((r + 128) lsr 8) ((g + 128) lsr 8) ((b + 128) lsr 8))
        done
      done
    done
  done;
  t.pixels <- out;
  t.spare <- pixels

(* Each lane's sum, no more than 255. *)
let add a b =
  let sum = a + b in
  let past = sum land over in
  sum lor (past - (past lsr 8)) land whole

type paint = { color : color; alpha : float; over : bool }

let light color = { color; alpha = 1.; over = false }

(* [part] of it, in 256ths, over what is there or added to it. *)
let blend there color part over =
  if over then
    (((there * (256 - part)) + (color * part) + half) lsr 8) land whole
  else add there ((((color * part) + half) lsr 8) land whole)

let put t x y color part over =
  if x >= 0 && y >= 0 && x < t.width && y < t.height then
    let at = (y * t.width) + x in
    t.pixels.(at) <- blend t.pixels.(at) color part over

let packed { red; green; blue } = spread (byte red) (byte green) (byte blue)
let in_256ths part = Float.to_int (256. *. Float.max 0. (Float.min 1. part))

(* Shared by the four pixels it is between. *)
let splat t color part over x y =
  let left = Float.floor x and top = Float.floor y in
  let right = Float.to_int ((x -. left) *. 16.)
  and down = Float.to_int ((y -. top) *. 16.) in
  let x = Float.to_int left and y = Float.to_int top in
  let left = (16 - right) * part and right = right * part in
  put t x y color ((left * (16 - down)) lsr 8) over;
  put t (x + 1) y color ((right * (16 - down)) lsr 8) over;
  put t x (y + 1) color ((left * down) lsr 8) over;
  put t (x + 1) (y + 1) color ((right * down) lsr 8) over

(* Past every edge by as much as a picture's size, a place is as good as
   nowhere. *)
let is_near t x y =
  let far = 4. *. Float.of_int (t.width + t.height) in
  Float.abs x < far && Float.abs y < far

let dot t { color; alpha; over } x y =
  if is_near t x y then splat t (packed color) (in_256ths alpha) over x y

let line t { color; alpha; over } (x, y) (x', y') =
  if is_near t x y && is_near t x' y' then
    let color = packed color and part = in_256ths alpha in
    let length = Float.max (Float.abs (x' -. x)) (Float.abs (y' -. y)) in
    let steps = Int.max 1 (Float.to_int (Float.ceil length)) in
    (* A line shorter than a pixel is as much fainter, or a curve of such
       lines would shine. *)
    let part =
      Float.to_int
        (Float.of_int part *. Float.min 1. (length /. Float.of_int steps))
    in
    if part > 0 then
      for i = 0 to steps - 1 do
        let along = Float.of_int i /. Float.of_int steps in
        splat t color part over
          (x +. ((x' -. x) *. along))
          (y +. ((y' -. y) *. along))
      done

type vertex = {
  x : float;
  y : float;
  color : color;
  alpha : float;
  u : float;
  v : float;
}

type cover = Plain | Textured of { wrap : bool }

let limited low high x = Float.max low (Float.min high x)

let triangle t ~over ~cover (a : vertex) (b : vertex) (c : vertex) =
  let abx = b.x -. a.x and aby = b.y -. a.y in
  let acx = c.x -. a.x and acy = c.y -. a.y in
  let area = (abx *. acy) -. (acx *. aby) in
  if
    is_near t a.x a.y && is_near t b.x b.y && is_near t c.x c.y
    && Float.abs area > 0.0001
  then
    (* How a value at each vertex changes by a pixel across and down, in
       65536ths, and what it is at the first. *)
    let across f =
      let x = f a and y = f b and z = f c in
      (((y -. x) *. acy) -. ((z -. x) *. aby)) /. area
    in
    let down f =
      let x = f a and y = f b and z = f c in
      (((z -. x) *. abx) -. ((y -. x) *. acx)) /. area
    in
    let red (p : vertex) = 255. *. limited 0. 1. p.color.red
    and green (p : vertex) = 255. *. limited 0. 1. p.color.green
    and blue (p : vertex) = 255. *. limited 0. 1. p.color.blue
    and alpha (p : vertex) = 256. *. limited 0. 1. p.alpha
    and texture_u (p : vertex) = limited (-64.) 64. p.u *. Float.of_int t.width
    and texture_v (p : vertex) =
      limited (-64.) 64. p.v *. Float.of_int t.height
    in
    let values = [| red; green; blue; alpha; texture_u; texture_v |] in
    let across = Array.map across values and down = Array.map down values in
    let first = Array.map (fun f -> f a) values in
    let step i = Float.to_int (limited (-1e6) 1e6 across.(i) *. 65536.) in
    let dr = step 0 and dg = step 1 and db = step 2 and da = step 3 in
    let du = step 4 and dv = step 5 in
    let { width; height; pixels; spare } = t in
    let textured, wrap =
      match cover with
      | Plain -> (false, false)
      | Textured { wrap } -> (true, wrap)
    in
    let top = Float.min a.y (Float.min b.y c.y)
    and foot = Float.max a.y (Float.max b.y c.y) in
    let y0 = Int.max 0 (Float.to_int (Float.ceil (top -. 0.5)))
    and y1 =
      Int.min (height - 1) (Float.to_int (Float.ceil (foot -. 0.5)) - 1)
    in
    for y = y0 to y1 do
      let py = Float.of_int y +. 0.5 in
      let low = ref Float.infinity and high = ref Float.neg_infinity in
      let edge (p : vertex) (q : vertex) =
        if Bool.to_int (p.y <= py) <> Bool.to_int (q.y <= py) then (
          let x = p.x +. ((py -. p.y) *. (q.x -. p.x) /. (q.y -. p.y)) in
          low := Float.min !low x;
          high := Float.max !high x)
      in
      edge a b;
      edge b c;
      edge c a;
      if !low < !high then
        let x0 = Int.max 0 (Float.to_int (Float.ceil (!low -. 0.5)))
        and x1 =
          Int.min (width - 1) (Float.to_int (Float.ceil (!high -. 0.5)) - 1)
        in
        let px = Float.of_int x0 +. 0.5 -. a.x and py = py -. a.y in
        let start i =
          Float.to_int
            (limited (-1e9) 1e9
               (first.(i) +. (across.(i) *. px) +. (down.(i) *. py))
            *. 65536.)
        in
        let r0 = start 0 and g0 = start 1 and b0 = start 2 and a0 = start 3 in
        let u0 = start 4 and v0 = start 5 in
        let row = y * width in
        for x = x0 to x1 do
          let i = x - x0 in
          let part = Int.max 0 (Int.min 256 ((a0 + (da * i)) asr 16)) in
          if part > 0 then
            let r = Int.max 0 (Int.min 255 ((r0 + (dr * i)) asr 16))
            and g = Int.max 0 (Int.min 255 ((g0 + (dg * i)) asr 16))
            and b = Int.max 0 (Int.min 255 ((b0 + (db * i)) asr 16)) in
            let color =
              if textured then
                let c =
                  sample spare width height wrap (u0 + (du * i)) (v0 + (dv * i))
                in
                spread
                  (((c lsr (2 * lane)) * (r + 1)) lsr 8)
                  (((c lsr lane) land 255 * (g + 1)) lsr 8)
                  ((c land 255 * (b + 1)) lsr 8)
              else spread r g b
            in
            pixels.(row + x) <- blend pixels.(row + x) color part over
        done
    done

let fan t ~over ~cover middle around =
  let count = Array.length around in
  for i = 0 to count - 1 do
    triangle t ~over ~cover middle around.(i) around.((i + 1) mod count)
  done

let rectangle t { color; alpha; over } (x, y) (x', y') =
  let corner x y = { x; y; color; alpha; u = 0.; v = 0. } in
  let a = corner x y
  and b = corner x' y
  and c = corner x' y'
  and d = corner x y' in
  triangle t ~over ~cover:Plain a b c;
  triangle t ~over ~cover:Plain a c d

type finish = {
  echo : float;
  echo_zoom : float;
  mirrored : bool;
  upside_down : bool;
  gain : float;
  tints : (color * color * color * color) option;
  brighten : bool;
  darken : bool;
  solarize : bool;
  invert : bool;
}

let plain =
  {
    echo = 0.;
    echo_zoom = 1.;
    mirrored = false;
    upside_down = false;
    gain = 1.;
    tints = None;
    brighten = false;
    darken = false;
    solarize = false;
    invert = false;
  }

(* What becomes of each brightness of a colour. *)
let finished f =
  Array.init 256 (fun c ->
      let when_ asked change x = if asked then change x else x in
      Float.min 1. (Float.of_int c /. 255. *. Float.max 0. f.gain)
      |> when_ f.brighten (fun x -> 1. -. ((1. -. x) *. (1. -. x)))
      |> when_ f.darken (fun x -> x *. x)
      |> when_ f.solarize (fun x -> 2. *. x *. (1. -. x))
      |> when_ f.invert (fun x -> 1. -. x)
      |> byte)

let picture t finish =
  let { width; height; pixels; _ } = t in
  let bytes = Bytes.create (width * height * 4) in
  let table = finished finish in
  let echo = in_256ths finish.echo in
  let zoom = limited 0.01 1000. (Float.abs finish.echo_zoom) in
  let start size =
    Float.to_int (Float.of_int size *. 32768. *. (1. -. (1. /. zoom)))
  in
  let step = Float.to_int (65536. /. zoom) in
  let along mirrored size i =
    let place = start size + (step * i) in
    if mirrored then ((size - 1) lsl 16) - place else place
  in
  let tinted = Option.is_some finish.tints in
  let white = { red = 1.; green = 1.; blue = 1. } in
  let nw, ne, sw, se =
    Option.value finish.tints ~default:(white, white, white, white)
  in
  for y = 0 to height - 1 do
    let v = along finish.upside_down height y in
    let down = Float.of_int y /. Float.of_int height in
    let tint part =
      let side a b =
        Float.to_int (65536. *. 256. *. limited 0. 1. (a +. ((b -. a) *. down)))
      in
      let left = side (part nw) (part sw)
      and right = side (part ne) (part se) in
      (left, (right - left) / width)
    in
    let r0, dr = tint (fun c -> c.red)
    and g0, dg = tint (fun c -> c.green)
    and b0, db = tint (fun c -> c.blue) in
    for x = 0 to width - 1 do
      let i = (y * width) + x in
      let c =
        if echo = 0 then pixels.(i)
        else
          let other =
            sample pixels width height true (along finish.mirrored width x) v
          in
          blend pixels.(i) other echo true
      in
      let r = c lsr (2 * lane)
      and g = (c lsr lane) land 255
      and b = c land 255 in
      let rgb =
        if tinted then
          let tint c from by = (c * ((from + (by * x)) asr 16)) lsr 8 in
          (table.(tint r r0 dr) lsl 16)
          lor (table.(tint g g0 dg) lsl 8)
          lor table.(tint b b0 db)
        else (table.(r) lsl 16) lor (table.(g) lsl 8) lor table.(b)
      in
      Bytes.set_int32_le bytes (i * 4) (Int32.of_int (rgb lor 0xff000000))
    done
  done;
  (* Nothing else holds the bytes. *)
  Guitype.Picture.make ~width ~height (Bytes.unsafe_to_string bytes)

module Drawing = Guitype.Drawing
module Color = Guitype.Color

type fit = { width : float; height : float }
type button = Previous | Play | Stop | Next

let cover_fit = { width = 6.6; height = 6.6 }
let song_fit = { width = 15.; height = 2.7 }
let transport_fit = { width = 15.; height = 1.9 }

let same_button a b =
  match (a, b) with
  | Previous, Previous | Play, Play | Stop, Stop | Next, Next -> true
  | (Previous | Play | Stop | Next), (Previous | Play | Stop | Next) -> false

let muted : Drawing.color = Mixed (Panel_text, Panel, 0.43)
let black : Drawing.color = Rgb (Color.rgb ~red:0 ~green:0 ~blue:0)
let green : Drawing.color = Rgb (Color.rgb ~red:70 ~green:160 ~blue:0)
let ink : Drawing.color = Mixed (Panel, black, 0.6)

let box left top width height : Drawing.rect =
  { left; top; right = left +. width; bottom = top +. height }

let inset by ({ left; top; right; bottom } : Drawing.rect) : Drawing.rect =
  {
    left = left +. by;
    top = top +. by;
    right = right -. by;
    bottom = bottom -. by;
  }

type pictured = Cover of string | Seen of Guitype.Picture.t | No_picture

let cover pictured ({ width; height; em; read; _ } : Drawing.size) =
  let frame = box 0. 0. width height in
  let icon = Drawing.icon (Type "audio") (inset (em *. 1.6) frame) in
  [
    Drawing.field Document frame;
    (match pictured with
    | Seen picture -> Drawing.pixels picture (inset 2. frame)
    | Cover file -> (
        match read ~height:(height *. 2.) file with
        | Some picture -> Drawing.picture picture (inset 2. frame)
        | None -> icon)
    | No_picture -> icon);
  ]

let song ~title ~artist ~left ({ width; em; _ } : Drawing.size) =
  let time =
    Option.fold left ~none:"" ~some:(fun seconds ->
        Printf.sprintf "-%d:%02d" (seconds / 60) (seconds mod 60))
  in
  let room = width -. Drawing.text_width ~size:em time -. em in
  let first = em *. 0.5 and second = em *. 1.9 in
  [
    Drawing.text ~bold:true ~within:width Panel_text ~size:em
      { x = 0.; y = first } title;
    Drawing.text ~within:room muted ~size:em { x = 0.; y = second } artist;
    Drawing.text ~align:Right muted ~size:em { x = width; y = second } time;
  ]

let polygon color corners =
  Drawing.fill color
    (Drawing.polygon
       (List.map (fun (x, y) : Drawing.point -> { x; y }) corners))

let rectangle color rect = Drawing.fill color (Drawing.rounded rect)

(* A symbol in the middle of a button, as MediaPlayer's of a [tall] one. *)
let symbol ~playing ~tall ~x ~y button =
  let half = tall /. 2. in
  let pointing color x ~forward =
    let tip = if forward then half else -.half in
    polygon color
      [ (x -. tip, y -. half); (x +. tip, y); (x -. tip, y +. half) ]
  in
  let bar x width = rectangle ink (box x (y -. half) width tall) in
  let stop = Float.round (tall /. 6.) in
  match button with
  | Previous ->
      [
        bar (x -. tall -. stop) stop;
        pointing ink (x -. half) ~forward:false;
        pointing ink (x +. half) ~forward:false;
      ]
  | Next ->
      [
        pointing ink (x -. half) ~forward:true;
        pointing ink (x +. half) ~forward:true;
        bar (x +. tall) stop;
      ]
  | Stop -> [ bar (x -. half) tall ]
  | Play ->
      let stem = Float.round (tall /. 3.) in
      [
        pointing
          (if playing then green else ink)
          (x -. (tall *. 0.7))
          ~forward:true;
        bar (x +. (tall *. 0.2)) stem;
        bar (x +. (tall *. 1.2) -. stem) stem;
      ]

let buttons = [ Previous; Play; Stop; Next ]

let transport ~playing ~pressed ({ width; height; em; _ } : Drawing.size) =
  let tall = Float.round (em *. 0.75) in
  let bottom = Float.round height in
  let edge i =
    let count = Float.of_int (List.length buttons) in
    Float.round (width *. Float.of_int i /. count)
  in
  List.mapi
    (fun i button ->
      let left = edge i
      and right =
        if i = List.length buttons - 1 then width else edge (i + 1) -. 1.
      in
      let frame : Drawing.rect = { left; top = 0.; right; bottom } in
      let x = Float.round ((left +. right) /. 2.) in
      let y = Float.round (bottom /. 2.) in
      let joined : Drawing.joined =
        match button with
        | Previous -> Right
        | Play | Stop -> Both
        | Next -> Left
      in
      let pressed = Option.equal same_button pressed (Some button) in
      Drawing.button ~pressed ~joined frame
      :: symbol ~playing ~tall ~x ~y button
      @ [ Drawing.area frame button ])
    buttons
  |> List.concat

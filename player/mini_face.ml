module Drawing = Guitype.Drawing

type fit = { width : float; height : float }

let cover_fit = { width = 6.6; height = 6.6 }
let song_fit = { width = 15.; height = 2.7 }
let muted : Drawing.color = Mixed (Panel_text, Panel, 0.43)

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

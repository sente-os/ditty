module Canvas = Guitype.Pixel_canvas

type settings = { on : bool; gain : float; bands : float list }

let count = 10
let most = 12.
let flat = { on = false; gain = 0.; bands = List.init count (fun _band -> 0.) }

let to_string t =
  String.concat " "
    ((if t.on then "on" else "off")
    :: List.map (Printf.sprintf "%.2f") (t.gain :: t.bands))

let level text =
  Option.bind (float_of_string_opt text) (fun db ->
      if Float.abs db <= most then Some db else None)

let of_string text =
  match String.split_on_char ' ' text with
  | on :: levels -> (
      match List.filter_map level levels with
      | gain :: bands when List.length bands = count ->
          Some { on = String.equal on "on"; gain; bands }
      | [] | _ :: _ -> None)
  | [] -> None

type control =
  | Close
  | Shade
  | On
  | Auto
  | Presets
  | Gain
  | Band of int
  | Volume
  | Balance

let title_bar ~shaded : Canvas.box =
  { x = 0; y = 0; width = (if shaded then 60 else 253); height = 14 }

let slider_top = 38
let slider_height = 63
let thumb = 11
let run = slider_height - thumb - 1
let gain_left = 21
let band_left i = 78 + (i * 18)

let within x y (left, top, width, height) =
  x >= left && x < left + width && y >= top && y < top + height

(* The strip's sliders: where one starts, and how far its thumb runs. *)
let volume_left = 61
let volume_run = 94
let balance_left = 164
let balance_run = 40
let strip_thumb = 3

let control_at ~shaded ~x ~y =
  let is = within x y in
  let slider left = is (left, slider_top, 14, slider_height) in
  if is (264, 3, 9, 9) then Some Close
  else if is (254, 3, 9, 9) then Some Shade
  else if shaded then
    if is (volume_left, 3, volume_run + strip_thumb, 9) then Some Volume
    else if is (balance_left, 3, balance_run + strip_thumb, 9) then Some Balance
    else None
  else if is (14, 18, 26, 12) then Some On
  else if is (40, 18, 32, 12) then Some Auto
  else if is (217, 18, 44, 12) then Some Presets
  else if slider gain_left then Some Gain
  else
    Option.map
      (fun i -> Band i)
      (List.find_opt (fun i -> slider (band_left i)) (List.init count Fun.id))

let value_at control ~x =
  let value left run =
    let along = Int.max 0 (Int.min run (x - left - (strip_thumb / 2))) in
    Float.of_int along /. Float.of_int run
  in
  match control with
  | Volume -> Some (value volume_left volume_run)
  | Balance -> Some ((value balance_left balance_run *. 2.) -. 1.)
  | Close | Shade | On | Auto | Presets | Gain | Band _ -> None

let level_at y =
  let along = y - slider_top - (thumb / 2) in
  let along = Int.max 0 (Int.min run along) in
  let db = most -. (2. *. most *. Float.of_int along /. Float.of_int run) in
  (* Flat is easy to find again. *)
  if Float.abs db < 0.5 then 0. else db

let slide control ~y t =
  match control with
  | Close | Shade | On | Auto | Presets | Volume | Balance -> t
  | Gain -> { t with gain = level_at y }
  | Band i ->
      {
        t with
        bands = List.mapi (fun j db -> if i = j then level_at y else db) t.bands;
      }

let part db = (db +. most) /. (2. *. most)
let graph_left = 86
let graph_top = 17
let graph_width = 113
let graph_height = 19

(* Straight from each band to the next, one of the skin's colours a height. *)
let curve piece t =
  let levels = Array.of_list t.bands in
  let last = Array.length levels - 1 in
  if last < 1 then []
  else
    List.init graph_width (fun x ->
        let along = Float.of_int (x * last) /. Float.of_int (graph_width - 1) in
        let i = Int.min (last - 1) (Float.to_int along) in
        let rest = along -. Float.of_int i in
        let db = (levels.(i) *. (1. -. rest)) +. (levels.(i + 1) *. rest) in
        let y =
          Float.to_int
            (Float.round ((1. -. part db) *. Float.of_int (graph_height - 1)))
        in
        piece (115, 294 + y) (1, 1) (graph_left + x, graph_top + y))

let draw skin ~auto t =
  let picture = Skin.picture skin Equalizer in
  let piece (x, y) (width, height) (at_x, at_y) =
    Canvas.Piece { picture; from = { x; y; width; height }; x = at_x; y = at_y }
  in
  let slider x db =
    let frame = Float.to_int (Float.round (part db *. 27.)) in
    let y = Float.to_int (Float.round ((1. -. part db) *. Float.of_int run)) in
    [
      piece
        (13 + (frame mod 14 * 15), if frame < 14 then 164 else 229)
        (14, slider_height) (x, slider_top);
      piece (0, 164) (thumb, thumb) (x + 1, slider_top + y);
    ]
  in
  List.concat
    [
      [
        piece (0, 0) (275, 116) (0, 0);
        piece (0, 134) (275, 14) (0, 0);
        piece ((if t.on then 69 else 10), 119) (26, 12) (14, 18);
        piece ((if auto then 95 else 36), 119) (32, 12) (40, 18);
        piece (224, 164) (44, 12) (217, 18);
        piece (0, 294) (graph_width, graph_height) (graph_left, graph_top);
      ];
      curve piece t;
      slider gain_left t.gain;
      List.concat (List.mapi (fun i db -> slider (band_left i) db) t.bands);
    ]

let draw_strip skin ~volume ~balance =
  let picture = Skin.picture skin Equalizer_strip in
  let piece (x, y) (width, height) (at_x, at_y) =
    Canvas.Piece { picture; from = { x; y; width; height }; x = at_x; y = at_y }
  in
  (* A thumb has a look on the left, one in the middle and one on the right. *)
  let thumb ~from ~left ~run value =
    let along = Float.to_int (Float.round (value *. Float.of_int run)) in
    let look = Int.min 2 (along * 3 / run) in
    piece (from + (look * strip_thumb), 30) (strip_thumb, 7) (left + along, 4)
  in
  [
    piece (0, 0) (275, 14) (0, 0);
    thumb ~from:1 ~left:volume_left ~run:volume_run volume;
    thumb ~from:11 ~left:balance_left ~run:balance_run ((balance +. 1.) /. 2.);
  ]

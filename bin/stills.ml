(* A picture of each of the visualiser's styles, as it shows music, for the
   window they are chosen in: run on the Mac, by scripts/visuals.sh.

     stills VISUALS.zip FOLDER *)

module Pack = Visualiser.Pack
module Show = Visualiser.Show
module Style = Visualiser.Style
module Picture = Guitype.Picture

let width = 240
let height = 180
let rate = 44100
let frame = Mtime.Span.(33 * ms)

(* Most need some seconds to fill the picture. *)
let first = 60
let last = 150

(* Something to hear: a drum, a bass and a chord, over two beats a second. *)
let sample side at =
  let t = Float.of_int at /. Float.of_int rate in
  let tone hertz = Float.sin (2. *. Float.pi *. hertz *. t) in
  let beat = Float.rem t 0.5 in
  let drum = Float.exp (-12. *. beat) *. tone 55. in
  let bass = 0.4 *. tone 82.4 in
  let chord =
    0.12
    *. (tone 329.6
       +. tone (440. +. side)
       +. tone 659.3 +. tone 1318.5 +. tone 3520.)
  in
  0.6 *. (drum +. bass +. chord)

let heard i : Show.heard =
  let window = Player.Spectrum.window in
  let start = i * rate * 33 / 1000 in
  let channel side = Array.init window (fun at -> sample side (start + at)) in
  { rate; left = channel 0.; right = channel 2. }

let all_heard = Array.init (last + 1) heard

(* How far its pixels are from its usual one: what shows most is the one with
   most to see. *)
let contrast (p : Picture.t) =
  let count = p.width * p.height in
  let light i =
    Char.code p.pixels.[(i * 4) + 1] + Char.code p.pixels.[(i * 4) + 2]
  in
  let sum = ref 0 in
  for i = 0 to count - 1 do
    sum := !sum + light i
  done;
  let mean = !sum / count in
  let apart = ref 0 in
  for i = 0 to count - 1 do
    apart := !apart + Int.abs (light i - mean)
  done;
  !apart / count

let still style =
  let show = Show.create ~choose:(fun _below -> 0) [ style ] in
  let rec next i best =
    if i > last then best
    else
      let picture =
        Show.frame show ~turns:false ~width ~height ~elapsed:frame all_heard.(i)
      in
      let best =
        if i < first || i mod 10 <> 0 then best
        else
          let found = contrast picture in
          match best with
          | Some (most, _) when most >= found -> best
          | Some _ | None -> Some (found, picture)
      in
      next (i + 1) best
  in
  Option.map snd (next 0 None)

let write folder (style : Style.t) =
  Option.iter
    (fun picture ->
      let path = Filename.concat folder (style.name ^ ".bmp") in
      Out_channel.with_open_bin path (fun file ->
          output_string file (Player.Bmp.encode picture)))
    (still style)

let make pack folder =
  let styles = Array.of_list (Pack.all pack) in
  let next = Atomic.make 0 in
  let rec work () =
    let i = Atomic.fetch_and_add next 1 in
    if i < Array.length styles then (
      write folder styles.(i);
      work ())
  in
  List.init (Domain.recommended_domain_count ()) (fun _ -> Domain.spawn work)
  |> List.iter Domain.join

let () =
  match Sys.argv with
  | [| _; zip; folder |] -> (
      match
        Pack.of_string (In_channel.with_open_bin zip In_channel.input_all)
      with
      | Ok pack -> make pack folder
      | Error e ->
          prerr_endline (zip ^ ": " ^ Pack.error_to_string e);
          exit 1)
  | _ ->
      prerr_endline "usage: stills VISUALS.zip FOLDER";
      exit 2

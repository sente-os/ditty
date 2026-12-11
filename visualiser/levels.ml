type parts = { bass : float; middle : float; treble : float }

type t = {
  frames : int;
  now : parts;
  smooth : parts;
  usual : parts;
  turned : float;
}

let all x = { bass = x; middle = x; treble = x }

let start =
  { frames = 0; now = all 1.; smooth = all 1.; usual = all 0.; turned = 0. }

let map2 f a b =
  {
    bass = f a.bass b.bass;
    middle = f a.middle b.middle;
    treble = f a.treble b.treble;
  }

let heard ~rate samples =
  let loud = Player.Spectrum.magnitudes samples in
  let between low high =
    let place hertz = hertz * Player.Spectrum.window / Int.max 1 rate in
    let sum = ref 0. in
    for
      i = Int.max 1 (place low) to Int.min (place high) (Array.length loud - 1)
    do
      sum := !sum +. loud.(i)
    done;
    !sum
  in
  {
    bass = between 20 250;
    middle = between 250 2500;
    treble = between 2500 12000;
  }

(* Below it, a silence, where nothing is louder than usual. *)
let silent = 0.0005
let most = 3.

let next ~rate samples t =
  let heard = heard ~rate samples in
  (* It learns what is usual at once, then slowly. *)
  let learns = if t.frames < 50 then 0.1 else 0.01 in
  let usual =
    map2 (fun was is -> was +. ((is -. was) *. learns)) t.usual heard
  in
  let now =
    map2
      (fun is usual ->
        if usual < silent then 1. else Float.min most (is /. usual))
      heard usual
  in
  let smooth =
    map2
      (fun was is -> was +. ((is -. was) *. if is > was then 0.4 else 0.1))
      t.smooth now
  in
  {
    frames = t.frames + 1;
    now;
    smooth;
    usual;
    turned = t.turned +. ((0.4 +. (0.6 *. smooth.bass)) /. 30.);
  }

let now t = t.now
let smooth t = t.smooth
let turned t = t.turned

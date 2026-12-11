let window = 1024
let bars = 19

(* Cooley and Tukey's, in place: [re] and [im] are put in the order of their
   places' bits reversed, then joined two by two. *)
let transform re im =
  let n = Array.length re in
  let j = ref 0 in
  for i = 0 to n - 2 do
    if i < !j then (
      let a = re.(i) in
      re.(i) <- re.(!j);
      re.(!j) <- a);
    let bit = ref (n / 2) in
    while !bit >= 1 && !j land !bit <> 0 do
      j := !j lxor !bit;
      bit := !bit / 2
    done;
    j := !j lor !bit
  done;
  let half = ref 1 in
  while !half < n do
    let turn = -.Float.pi /. Float.of_int !half in
    for k = 0 to !half - 1 do
      let angle = turn *. Float.of_int k in
      let c = Float.cos angle and s = Float.sin angle in
      let at = ref k in
      while !at < n do
        let other = !at + !half in
        let x = (re.(other) *. c) -. (im.(other) *. s) in
        let y = (re.(other) *. s) +. (im.(other) *. c) in
        re.(other) <- re.(!at) -. x;
        im.(other) <- im.(!at) -. y;
        re.(!at) <- re.(!at) +. x;
        im.(!at) <- im.(!at) +. y;
        at := other + !half
      done
    done;
    half := !half * 2
  done

(* Hann's, so a tone between two pitches is not heard at all of them. *)
let hann =
  Array.init window (fun i ->
      0.5
      -. 0.5
         *. Float.cos (2. *. Float.pi *. Float.of_int i /. Float.of_int window))

let lowest = 50.
let highest = 16000.

(* In decibels: the range a bar shows, and how much louder higher pitches are
   shown an octave, as music has less of them. *)
let range = 40.
let tilt = 3.5

(* Above a full tone's, as loud music is loud at every pitch at once. *)
let top = 6.

let magnitudes samples =
  if Array.length samples <> window then
    invalid_arg "Spectrum.magnitudes: not a window of samples";
  let re = Array.mapi (fun i x -> x *. hann.(i)) samples in
  let im = Array.make window 0. in
  transform re im;
  Array.init (window / 2) (fun i ->
      Float.hypot re.(i) im.(i) *. 4. /. Float.of_int window)

let loudness ~rate samples =
  let magnitudes = magnitudes samples in
  let hertz bar =
    lowest
    *. Float.pow (highest /. lowest) (Float.of_int bar /. Float.of_int bars)
  in
  let place hertz =
    Float.to_int
      (Float.round (hertz *. Float.of_int window /. Float.of_int rate))
  in
  Array.init bars (fun bar ->
      let from = Int.max 1 (place (hertz bar)) in
      let upto = Int.max from (place (hertz (bar + 1)) - 1) in
      let loudest = ref 0. in
      for i = from to Int.min upto ((window / 2) - 1) do
        loudest := Float.max !loudest magnitudes.(i)
      done;
      let decibels =
        (20. *. Float.log10 (Float.max 1e-9 !loudest))
        +. (tilt *. Float.log2 (hertz bar /. lowest))
      in
      Float.max 0. (Float.min 1. (1. +. ((decibels -. top) /. range))))

type falling = { level : float; peak : float; speed : float }
type t = falling array

let silent = Array.make bars { level = 0.; peak = 0.; speed = 0. }

(* A frame's. *)
let fall = 0.05
let pull = 0.002

let next heard t =
  let after =
    Array.mapi
      (fun i { level; peak; speed } ->
        let heard = if i < Array.length heard then heard.(i) else 0. in
        let level = Float.max heard (Float.max 0. (level -. fall)) in
        if level >= peak then { level; peak = level; speed = 0. }
        else
          {
            level;
            peak = Float.max level (peak -. speed);
            speed = speed +. pull;
          })
      t
  in
  let rests = Array.for_all (fun b -> b.level <= 0. && b.peak <= 0.) in
  if rests t && rests after then t else after

let get f t i = if i >= 0 && i < Array.length t then f t.(i) else 0.
let bar = get (fun b -> b.level)
let peak = get (fun b -> b.peak)

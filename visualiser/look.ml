type t = {
  corners : (float * float) array;
  wrap : bool;
  fade : Surface.color;
  before : strength:float -> Surface.t -> unit;
  draw : strength:float -> Surface.t -> unit;
  finish : Surface.finish;
}

let mix a b part = a +. ((b -. a) *. part)

let mix_color (a : Surface.color) (b : Surface.color) part : Surface.color =
  {
    red = mix a.red b.red part;
    green = mix a.green b.green part;
    blue = mix a.blue b.blue part;
  }

let white : Surface.color = { red = 1.; green = 1.; blue = 1. }

let mix_tints a b part =
  match (a, b) with
  | None, None -> None
  | (Some _ | None), (Some _ | None) ->
      let plain = (white, white, white, white) in
      let nw, ne, sw, se = Option.value a ~default:plain in
      let nw', ne', sw', se' = Option.value b ~default:plain in
      Some
        ( mix_color nw nw' part,
          mix_color ne ne' part,
          mix_color sw sw' part,
          mix_color se se' part )

let finish (a : Surface.finish) (b : Surface.finish) part : Surface.finish =
  (* What cannot be part one and part the other changes half way. *)
  let most = if part < 0.5 then a else b in
  let same_way =
    Bool.equal a.mirrored b.mirrored && Bool.equal a.upside_down b.upside_down
  in
  {
    most with
    echo =
      (if same_way then mix a.echo b.echo part
       else most.echo *. Float.abs ((2. *. part) -. 1.));
    echo_zoom = mix a.echo_zoom b.echo_zoom part;
    gain = mix a.gain b.gain part;
    tints = mix_tints a.tints b.tints part;
  }

let between a b part =
  let both f g ~strength surface =
    f ~strength:(strength *. (1. -. part)) surface;
    g ~strength:(strength *. part) surface
  in
  {
    corners =
      Array.mapi
        (fun i (u, v) ->
          let u', v' =
            if i < Array.length b.corners then b.corners.(i) else (u, v)
          in
          (mix u u' part, mix v v' part))
        a.corners;
    wrap = (if part < 0.5 then a.wrap else b.wrap);
    fade = mix_color a.fade b.fade part;
    before = both a.before b.before;
    draw = both a.draw b.draw;
    finish = finish a.finish b.finish part;
  }

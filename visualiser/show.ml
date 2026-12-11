type shown = { name : string; run : Style.running }

type t = {
  choose : int -> int;
  mutable styles : Style.t list;
  mutable surface : Surface.t;
  mutable levels : Levels.t;
  mutable now : shown option;
  (* What it turns from, and how far it has turned, from 0 to 1. *)
  mutable before : (shown * float) option;
  mutable since : Mtime.Span.t;
}

type heard = { rate : int; left : float array; right : float array }

let each = Mtime.Span.(25 * s)
let turning = Mtime.Span.(2500 * ms)
let name t = Option.map (fun { name; _ } -> name) t.now

let turn_to t next =
  t.since <- Mtime.Span.zero;
  t.before <- Option.map (fun now -> (now, 0.)) t.now;
  t.now <- Some next

let start t ({ name; start } : Style.t) =
  Option.map (fun run -> { name; run }) (start ~seed:(t.choose 1_000_000))

let show t style = Option.iter (turn_to t) (start t style)
let among t styles = t.styles <- styles

let turn t =
  let is_shown (style : Style.t) =
    Option.equal String.equal (name t) (Some style.name)
  in
  let rec any styles =
    match List.nth_opt styles (t.choose (Int.max 1 (List.length styles))) with
    | None -> None
    | Some style -> (
        match start t style with
        | Some _ as started -> started
        | None ->
            any
              (List.filter
                 (fun (other : Style.t) ->
                   not (String.equal other.name style.name))
                 styles))
  in
  t.since <- Mtime.Span.zero;
  Option.iter (turn_to t)
    (any (List.filter (fun style -> not (is_shown style)) t.styles))

let create ~choose styles =
  let t =
    {
      choose;
      styles;
      surface = Surface.black ~width:1 ~height:1;
      levels = Levels.start;
      now = None;
      before = None;
      since = Mtime.Span.zero;
    }
  in
  turn t;
  t

let frame t ~turns ~width ~height ~elapsed { rate; left; right } =
  if Surface.width t.surface <> width || Surface.height t.surface <> height then
    t.surface <- Surface.black ~width ~height;
  t.since <- Mtime.Span.add t.since elapsed;
  t.before <-
    Option.bind t.before (fun (style, part) ->
        let part =
          part
          +. (Mtime.Span.to_float_ns elapsed /. Mtime.Span.to_float_ns turning)
        in
        if part >= 1. then None else Some (style, part));
  if turns && Mtime.Span.is_longer t.since ~than:each then turn t;
  let both =
    Array.mapi
      (fun i l -> if i < Array.length right then (l +. right.(i)) /. 2. else l)
      left
  in
  t.levels <- Levels.next ~rate both t.levels;
  let moment : Moment.t =
    {
      elapsed;
      levels = t.levels;
      left;
      right;
      loudness = Player.Spectrum.loudness ~rate both;
    }
  in
  let look { run; _ } = run moment ~width ~height in
  match t.now with
  | None -> Surface.picture t.surface Surface.plain
  | Some now ->
      let look =
        match t.before with
        | None -> look now
        | Some (before, part) -> Look.between (look before) (look now) part
      in
      look.before ~strength:1. t.surface;
      Surface.warp t.surface look.corners ~wrap:look.wrap ~fade:look.fade;
      look.draw ~strength:1. t.surface;
      Surface.picture t.surface look.finish

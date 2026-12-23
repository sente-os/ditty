module Color = Guitype.Color
module R = Guitype.Reactive
module Icon = Guitype.Icon
module Drawing = Guitype.Drawing
module Canvas = Guitype.Canvas
module Scroll = Guitype.Scroll
module Frame = Guitype.Frame
module Empty = Guitype.Empty
module Pages = Guitype.Pages

type 'a cover = {
  title : string;
  picture : string option;
  icon : Icon.source option;
  note : string;
  value : 'a;
}

type empty = { title : string; hint : string }

let box = 0.75

let sides aspect =
  let high = 13. *. Float.sqrt (box /. aspect) in
  (high *. aspect, high)

(* So many columns of covers of the aspect across, with their gaps. *)
let across columns aspect =
  1.5 +. (Float.of_int columns *. (fst (sides aspect) +. 1.5)) +. 0.5

let narrowest = across 3
let widest = across 5

type plan = {
  em : float;
  columns : int;
  cover : float;
  wide : float;
  tall : float;
  line : float;
  gap : float;
}

let plan ~aspect ~width ~em =
  let least = Float.round (em *. fst (sides aspect)) in
  let line = Float.ceil (em *. 1.36) in
  let gap = Float.round (em *. 1.5) in
  let columns = Int.max 1 (Int.of_float ((width -. gap) /. (least +. gap))) in
  let wide = ((width -. gap) /. Float.of_int columns) -. gap in
  let cover = Float.round (wide /. aspect) in
  {
    em;
    columns;
    cover;
    wide;
    tall = cover +. Float.round (em /. 2.) +. (2. *. line);
    line;
    gap;
  }

let cell { columns; wide; tall; gap; _ } i : Drawing.rect =
  let left = gap +. (Float.of_int (i mod columns) *. (wide +. gap)) in
  let top = gap +. (Float.of_int (i / columns) *. (tall +. gap)) in
  {
    left = Float.round left;
    top;
    right = Float.round (left +. wide);
    bottom = top +. tall;
  }

let picture_of plan (cell : Drawing.rect) =
  { cell with bottom = cell.top +. plan.cover }

let inset ({ left; top; right; bottom } : Drawing.rect) by : Drawing.rect =
  {
    left = left +. by;
    top = top +. by;
    right = right -. by;
    bottom = bottom -. by;
  }

let frame ~aspect ~width ~em i =
  let plan = plan ~aspect ~width ~em in
  picture_of plan (cell plan i)

let rows { columns; _ } count = (count + columns - 1) / columns

let height ~aspect count (size : Drawing.size) =
  let ({ tall; gap; em; _ } as plan) =
    plan ~aspect ~width:size.width ~em:size.em
  in
  let rows = rows plan count in
  if count = 0 then 14. else (gap +. (Float.of_int rows *. (tall +. gap))) /. em

let lines ~em ~wide title =
  let width = Drawing.text_width ~size:em in
  let line text = (text, Float.min wide (width text)) in
  let rec break before =
    match String.rindex_from_opt title before ' ' with
    | Some space when space > 0 ->
        let first = String.sub title 0 space in
        if width first <= wide then
          [
            first; String.sub title (space + 1) (String.length title - space - 1);
          ]
        else break (space - 1)
    | Some _ | None -> [ title ]
  in
  if width title <= wide then [ line title ]
  else List.map line (break (String.length title - 1))

let black = Drawing.Rgb Color.black
let muted : Drawing.color = Mixed (Document_text, Document, 0.4)

let draw_box plan ~(read : ?height:float -> string -> Drawing.picture option)
    ~frame:({ left; top; right; bottom } as frame : Drawing.rect) (c : _ cover)
    =
  let em = plan.em in
  (* Twice as high as its frame, which is in points: a screen at 200% has two
     pixels to each. *)
  match
    Option.bind c.picture (fun file -> read ~height:(plan.cover *. 2.) file)
  with
  | Some picture -> [ Drawing.picture picture frame ]
  | None ->
      let center = (left +. right) /. 2. and middle = (top +. bottom) /. 2. in
      Drawing.fill
        (Mixed (Document, black, 0.15))
        (Drawing.rounded ~radius:(Float.round (em /. 3.)) frame)
      ::
      (match c.icon with
      | Some icon ->
          let half = Float.round (plan.wide /. 4.) in
          let left = Float.round (center -. half)
          and top = Float.round (middle -. half) in
          [
            Drawing.icon icon
              {
                left;
                top;
                right = left +. (half *. 2.);
                bottom = top +. (half *. 2.);
              };
          ]
      | None when String.equal c.note "" -> []
      | None ->
          [
            Drawing.text ~align:Center ~within:plan.wide muted ~size:em
              { x = center; y = middle } c.note;
          ])

let draw_cover plan ~read ~lines ~selected i (c : _ cover) =
  let em = plan.em in
  let cell = cell plan i in
  let frame = picture_of plan cell in
  let center = (cell.left +. cell.right) /. 2. in
  let outline =
    let width = Float.max 2. (Float.round (em /. 6.)) in
    if selected then
      [
        Drawing.stroke Highlight ~width
          (Drawing.rounded (inset frame (-.(width /. 2.) -. 1.)));
      ]
    else []
  in
  let title row (text, wide) =
    let y =
      frame.bottom
      +. Float.round (em /. 2.)
      +. (plan.line *. (Float.of_int row +. 0.5))
    in
    let half = (wide /. 2.) +. 4. in
    (if selected then
       [
         Drawing.fill Selected
           (Drawing.rounded ~radius:3.
              {
                left = center -. half;
                top = y -. (plan.line /. 2.);
                right = center +. half;
                bottom = y +. (plan.line /. 2.);
              });
       ]
     else [])
    @ [
        Drawing.text ~align:Center ~within:plan.wide
          (if selected then Selected_text else Document_text)
          ~size:em { x = center; y } text;
      ]
  in
  draw_box plan ~read ~frame c
  @ outline
  @ List.concat (List.mapi title (lines ~em ~wide:plan.wide c.title))
  @ [ Drawing.area cell (Some c.value) ]

let drawn { tall; gap; _ } ({ top; bottom; _ } : Drawing.rect) =
  let row y = Float.to_int (Float.floor ((y -. gap) /. (tall +. gap))) in
  let more = bottom -. top in
  (row (top -. more), row (bottom +. more))

let make ~covers ~selected ~on_select ~on_open ?(on_delete = fun _ -> ())
    ?(on_end = fun () -> ()) ?(aspect : float R.fixed = Const box)
    ?narrowest:least ?widest:most ?(empty = R.Const { title = ""; hint = "" })
    () =
  R.untrack @@ fun () ->
  let aspect = R.fixed aspect in
  let plan ({ width; em; _ } : Drawing.size) = plan ~aspect ~width ~em in
  let at_end, set_at_end = R.create_signal ~equals:Bool.equal false in
  let measured = Hashtbl.create 64 in
  let lines ~em ~wide title =
    let key = Printf.sprintf "%g %g %s" em wide title in
    match Hashtbl.find_opt measured key with
    | Some lines -> lines
    | None ->
        let found = lines ~em ~wide title in
        Hashtbl.replace measured key found;
        found
  in
  let place () =
    List.find_index (fun (c : _ cover) -> R.get selected c.value) (R.get covers)
  in
  let columns = ref 1 in
  let draw (size : Drawing.size) =
    let plan = plan size in
    let whole : Drawing.rect =
      { left = 0.; top = 0.; right = size.width; bottom = size.height }
    in
    Drawing.area whole None
    ::
    (match R.get covers with
    | [] ->
        R.set set_at_end false;
        []
    | covers ->
        let first, last = drawn plan (size.seen ()) in
        R.set set_at_end (last >= rows plan (List.length covers) - 1);
        List.concat
          (List.mapi
             (fun i (c : _ cover) ->
               let row = i / plan.columns in
               if row < first || row > last then []
               else
                 draw_cover plan ~read:size.read ~lines
                   ~selected:(R.get selected c.value) i c)
             covers))
  in
  let visible (size : Drawing.size) =
    Option.map (fun i -> inset (cell (plan size) i) (-.size.em)) (place ())
  in
  let go to_ =
    let last = List.length (R.get covers) - 1 in
    let i = match place () with None -> 0 | Some i -> to_ i last in
    if i >= 0 && i <= last then
      Option.iter
        (fun (c : _ cover) -> on_select (Some c.value))
        (List.nth_opt (R.get covers) i)
  in
  let chosen f =
    Option.iter
      (fun (c : _ cover) -> f c.value)
      (Option.bind (place ()) (List.nth_opt (R.get covers)))
  in
  let canvas =
    Canvas.make
      ~width:(Const (fst (sides aspect) +. 3.))
      ~height:
        (Const (fun size -> height ~aspect (List.length (R.get covers)) size))
      ~draw:(Const draw) ~visible:(Const visible) ~on_press:on_select
      ~on_double_press:(Option.iter on_open)
      ~on_size:(fun size -> columns := (plan size).columns)
      ~on_key:(function
        | Left -> go (fun i _ -> Int.max 0 (i - 1))
        | Right -> go (fun i last -> Int.min last (i + 1))
        | Up -> go (fun i _ -> if i >= !columns then i - !columns else i)
        | Down -> go (fun i last -> Int.min last (i + !columns))
        | Home -> go (fun _ _ -> 0)
        | End -> go (fun _ last -> last)
        | Enter -> chosen on_open
        | Delete -> chosen on_delete
        | Page_up | Page_down | Escape | Backspace | Char _ | Command _ -> ())
      ()
  in
  let count =
    R.create_memo ~equals:Int.equal (fun () -> List.length (R.get covers))
  in
  R.create_effect (fun () ->
      ignore (R.get count : int);
      if R.get at_end then R.untrack on_end);
  let nothing =
    Empty.make ~document:(Const true)
      ~title:(Derived (fun () -> (R.get empty).title))
      ~hint:(Derived (fun () -> (R.get empty).hint))
      ()
  in
  Pages.make
    ~shown:(Derived (fun () -> if R.get count = 0 then 1 else 0))
    ~children:
      [
        Const
          (Scroll.make ~border:(Const false)
             ~children:
               [
                 Const
                   (Frame.make
                      ~width:
                        (Const
                           (Frame.Between
                              ( (match least with
                                | Some least -> R.fixed least
                                | None -> narrowest aspect),
                                match most with
                                | Some most -> R.fixed most
                                | None -> widest aspect )))
                      ~children:[ Const canvas ] ());
               ]
             ());
        Const nothing;
      ]
    ()

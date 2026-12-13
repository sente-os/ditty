module R = Guitype.Reactive
module Backdrop = Guitype.Backdrop
module Icon = Guitype.Icon
module Drawing = Guitype.Drawing
module Canvas = Guitype.Canvas
module Column = Guitype.Column
module Frame = Guitype.Frame
module Glue = Guitype.Glue
module Row = Guitype.Row
module Scroll = Guitype.Scroll
module Search_field = Guitype.Search_field
module Show = Guitype.Show

type 'a item = {
  icon : Icon.source;
  name : string;
  detail : string;
  group : string;
  value : 'a;
}

type 'a row = Heading of string | Item of int * 'a item

let rows items =
  let row group (i, item) =
    ( item.group,
      if String.equal item.group "" || String.equal item.group group then
        [ Item (i, item) ]
      else [ Heading item.group; Item (i, item) ] )
  in
  let (_ : string), rows =
    List.fold_left_map row "" (List.mapi (fun i item -> (i, item)) items)
  in
  List.concat rows

let gap em = Float.round (em /. 2.)
let line size = Float.ceil (size *. 1.36)
let grid length = Float.round (length /. 4.) *. 4.
let icon_size em = Float.round (em *. 8. /. 3.)
let name_size em = em *. 1.35
let middle = 0.71

let row_height em = function
  | Heading _ -> grid (line (em *. 0.85) +. (gap em *. 2.))
  | Item (_, { detail; _ }) ->
      let lines =
        line (name_size em) +. if String.equal detail "" then 0. else line em
      in
      grid (Float.max (icon_size em) lines +. Float.round (gap em *. 1.5))

let keys_height em = grid (line em +. (gap em *. 3.)) -. 1.

let height rows em =
  List.fold_left (fun h row -> h +. row_height em row) 0. rows

let reach ~selected rows em =
  let rec find ~heading top = function
    | [] -> None
    | (Heading _ as row) :: rest ->
        find ~heading:(Some top) (top +. row_height em row) rest
    | (Item (_, item) as row) :: rest ->
        let bottom = top +. row_height em row in
        if selected item.value then
          Some (Option.value heading ~default:top, bottom)
        else find ~heading:None bottom rest
  in
  find ~heading:None 0. rows

let muted ~on text : Drawing.color = Mixed (text, on, 0.39)
let margin em = Float.round (gap em *. 2.5)
let text_left em = margin em +. icon_size em +. (gap em *. 2.)

let draw_return ~em ~right ~middle color =
  let size = Float.round em in
  let left = right -. (size *. 1.3) and arm = size /. 3. in
  let at x y : Drawing.point = { x; y } in
  ( left,
    Drawing.stroke color
      ~width:(Float.max 1. (Float.round (em /. 8.)))
      [
        Move_to (at right (middle -. (size /. 2.)));
        Line_to (at right middle);
        Line_to (at left middle);
        Move_to (at (left +. arm) (middle -. arm));
        Line_to (at left middle);
        Line_to (at (left +. arm) (middle +. arm));
      ] )

let draw_item ~em ~selected
    ({ left; top; right; bottom } as frame : Drawing.rect) i item =
  let gap = gap em and center = (top +. bottom) /. 2. in
  let ink : Drawing.color = Document_text in
  let muted = muted ~on:Panel ink in
  let icon = icon_size em in
  let icon_left = left +. margin em in
  let icon_top = Float.round (center -. (icon /. 2.)) in
  let text_left = left +. text_left em in
  let edge = right -. margin em in
  let edge, key =
    if selected then
      let left, arrow =
        draw_return ~em ~right:edge ~middle:(Float.round center) muted
      in
      (left -. (gap *. 3.), [ arrow ])
    else if i < 9 then
      let hint = "Alt+" ^ Int.to_string (i + 1) in
      ( edge -. Drawing.text_width ~size:em hint -. (gap *. 3.),
        [
          Drawing.text ~align:Right muted ~size:em { x = edge; y = center } hint;
        ] )
    else (edge, [])
  in
  let within = Float.max 0. (edge -. text_left) in
  let name = name_size em in
  let has_detail = not (String.equal item.detail "") in
  let first =
    center -. ((line name +. if has_detail then line em else 0.) /. 2.)
  in
  let ring : Drawing.rect =
    let aside = gap /. 2. and above = gap /. 3. in
    {
      left = left +. aside;
      top = top +. above;
      right = right -. aside;
      bottom = bottom -. above;
    }
  in
  (if selected then
     [
       Drawing.stroke Link ~width:(em /. 8.)
         (Drawing.rounded ~radius:(em *. 0.4) ring);
     ]
   else [])
  @ [
      Drawing.icon item.icon
        {
          left = icon_left;
          top = icon_top;
          right = icon_left +. icon;
          bottom = icon_top +. icon;
        };
      Drawing.text ~bold:selected ~within ink ~size:name
        { x = text_left; y = first +. (name *. middle) }
        item.name;
    ]
  @ (if has_detail then
       [
         Drawing.text ~within ~cut:Middle muted ~size:em
           { x = text_left; y = first +. line name +. (em *. middle) }
           item.detail;
       ]
     else [])
  @ key
  @ [ Drawing.area frame item.value ]

let draw_keys keys ({ em; width; height; _ } : Drawing.size) =
  let y = height /. 2. in
  let muted = muted ~on:Panel Panel_text in
  let says (says, key) = says ^ "  " ^ key in
  match keys with
  | [] -> []
  | [ key ] ->
      [
        Drawing.text ~align:Right muted ~size:em
          { x = width -. 2.; y }
          (says key);
      ]
  | key :: other :: _ ->
      [
        Drawing.text ~align:Right muted ~size:em
          { x = width -. 2.; y }
          (says key);
        Drawing.text muted ~size:em { x = 1.; y } (says other);
      ]

let draw ~rows ~selected ({ width; em; _ } : Drawing.size) =
  let draw_row top row =
    let bottom = top +. row_height em row in
    ( bottom,
      match row with
      | Heading text ->
          [
            Drawing.text ~bold:true
              (Mixed (Document_text, Panel, 0.5))
              ~size:(em *. 0.85)
              { x = margin em; y = bottom -. (gap em /. 2.) -. (em *. 0.55) }
              text;
          ]
      | Item (i, item) ->
          draw_item ~em ~selected:(selected item.value)
            { left = 0.; top; right = width; bottom }
            i item )
  in
  let (_ : float), drawn = List.fold_left_map draw_row 0. rows in
  List.concat drawn

let canvas ~items ~selected ~on_select ~on_open ~on_reveal =
  let items () = R.get items in
  let place () =
    List.find_index (fun item -> R.get selected item.value) (items ())
  in
  let chosen f =
    Option.iter
      (fun item -> f item.value)
      (Option.bind (place ()) (List.nth_opt (items ())))
  in
  let go by =
    let last = List.length (items ()) - 1 in
    let i = Option.value (place ()) ~default:(-1) + by in
    Option.iter
      (fun item -> on_select item.value)
      (List.nth_opt (items ()) (Int.max 0 (Int.min last i)))
  in
  let draw size =
    draw ~rows:(rows (items ())) ~selected:(R.get selected) size
  in
  let visible ({ em; width; _ } : Drawing.size) =
    Option.map
      (fun (top, bottom) : Drawing.rect ->
        { left = 0.; top; right = width; bottom })
      (reach ~selected:(R.get selected) (rows (items ())) em)
  in
  Canvas.make ~width:(Const 8.)
    ~height:
      (Const
         (fun ({ em; _ } : Drawing.size) -> height (rows (items ())) em /. em))
    ~draw:(Const draw) ~visible:(Const visible)
    ~on_press:(fun value ->
      on_select value;
      on_open value)
    ~on_key:(function
      | Up -> go (-1)
      | Down -> go 1
      | Enter -> chosen on_open
      | Command Enter -> Option.iter chosen on_reveal
      | Command (Char ('1' .. '9' as c)) ->
          Option.iter
            (fun item -> on_open item.value)
            (List.nth_opt (items ()) (Char.code c - Char.code '1'))
      | Left | Right | Page_up | Page_down | Home | End | Escape | Backspace
      | Delete | Char _ | Command _ ->
          ())
    ()

let keys ~on_reveal =
  let keys =
    ("Open", "Enter")
    ::
    (if Option.is_some on_reveal then [ ("Show in Tracker", "Alt+Enter") ]
     else [])
  in
  Canvas.make ~width:(Const 8.)
    ~height:(Const (fun ({ em; _ } : Drawing.size) -> keys_height em /. em))
    ~draw:(Const (draw_keys keys))
    ()

let nothing ~says =
  let draw ({ em; height; width; _ } : Drawing.size) =
    [
      Drawing.text ~within:width
        (muted ~on:Panel Panel_text)
        ~size:em
        { x = text_left em -. gap em; y = height /. 2. }
        (R.get says);
    ]
  in
  Canvas.make ~width:(Const 8.)
    ~height:(Const (fun ({ em; _ } : Drawing.size) -> keys_height em /. em))
    ~draw:(Const draw) ()

let exactly ~em =
  Option.map (fun points -> R.Const (Frame.Exactly (points /. em)))

let sized ~em ?width ?height view =
  Frame.make ?width:(exactly ~em width) ?height:(exactly ~em height)
    ~children:[ Const view ] ()

let views = List.map (fun view -> R.Const view)
let points ~em points : Guitype.spacing R.fixed = Const (Ems (points /. em))

(* Around the list, so that it stays inside the rounded corners. *)
let side = 5.
let list_top = 5.
let list_bottom = 7.
let outer em = grid (em *. 0.7)
let query_height em = grid (em *. 3.6)

(* Where the query's place begins, its text then over the items' names. *)
let query_left em = side +. text_left em -. grid em

let draw_shape ~found ({ width; height; em; _ } : Drawing.size) =
  let radius = em *. 0.55 in
  let left = query_left em +. 1. and top = 1. in
  let right = width -. 2. and bottom = height -. 2. in
  let step = query_height em +. 1. in
  let at x y : Drawing.point = { x; y } in
  let corners =
    at left top :: at right top :: at right bottom
    ::
    (if found then [ at 1. bottom; at 1. step; at left step ]
     else [ at left bottom ])
  in
  let shape = Drawing.polygon ~radius corners in
  [ Drawing.fill Document shape ]
  @ (if found then
       [
         Drawing.stroke Panel ~width:1.
           [ Move_to (at (left -. radius) step); Line_to (at right step) ];
       ]
     else [])
  @ [ Drawing.stroke (Mixed (Panel, Panel_text, 0.38)) ~width:1. shape ]

let field ~em ~icon ~hint ~query ~on_query =
  let gap = outer em and height = query_height em in
  let inset = grid em -. Float.round (em /. 2.) in
  let glue = Glue.make in
  let place =
    Search_field.make ~hint ~size:(Const 1.8) ~border:(Const false) ~text:query
      ~on_change:on_query ()
  in
  sized ~em ~height
    (Row.make ~spacing:(Const No_spacing)
       ~children:
         (views
            [
              sized ~em
                ~width:(query_left em -. gap)
                (Row.make ~spacing:(Const No_spacing)
                   ~children:
                     (views
                        [
                          glue ();
                          Icon.make ~size:(Const 32.) ~source:icon ();
                          glue ();
                        ])
                   ());
              (* Inside the outline over it and under it. *)
              Column.make ~spacing:(Const No_spacing)
                ~margin_left:(points ~em (gap +. inset))
                ~margin_right:(points ~em inset) ~margin_top:(points ~em 3.)
                ~margin_bottom:(points ~em 3.)
                ~children:(views [ sized ~em ~height:(height -. 6.) place ])
                ();
            ])
       ())

let make ~icon ~hint ~query ~on_query ~items ~selected ~on_select ~on_open
    ?on_reveal ?(empty = R.Const "") () =
  R.untrack @@ fun () ->
  let em = Drawing.font_size () in
  let found =
    R.create_memo ~equals:Bool.equal (fun () ->
        not (List.is_empty (R.get items)))
  in
  let says = R.create_memo ~equals:String.equal (fun () -> R.get empty) in
  let silent () = (not (R.get found)) && not (String.equal (R.get says) "") in
  let alone () = (not (R.get found)) && String.equal (R.get says) "" in
  let show when_ view =
    Show.make ~when_:(R.Derived when_) ~children:[ Const view ] ()
  in
  let list () =
    Row.make ~margin_left:(points ~em side) ~margin_right:(points ~em side)
      ~margin_top:(points ~em list_top) ~margin_bottom:(points ~em list_bottom)
      ~children:
        (views
           [
             Scroll.make ~fitted:(Const true)
               ~children:
                 (views
                    [ canvas ~items ~selected ~on_select ~on_open ~on_reveal ])
               ();
           ])
      ()
  in
  let shape =
    Backdrop.make
      ~draw:(Derived (fun () -> draw_shape ~found:(R.get found)))
      ~children:
        (views
           [
             Column.make ~spacing:(Const No_spacing)
               ~children:
                 (views
                    [
                      field ~em ~icon ~hint ~query ~on_query;
                      show (fun () -> R.get found) list;
                    ])
               ();
           ])
      ()
  in
  let gap = outer em in
  Column.make ~spacing:(Const No_spacing) ~margin_left:(points ~em gap)
    ~margin_right:(points ~em gap) ~margin_top:(points ~em gap)
    ~children:
      (views
         [
           shape;
           show (fun () -> R.get found) (fun () -> keys ~on_reveal);
           show silent (fun () -> nothing ~says);
           show alone (fun () -> sized ~em ~height:gap (Glue.make ()));
         ])
    ()

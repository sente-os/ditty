type sheet =
  | Main
  | Titlebar
  | Buttons
  | Numbers
  | Status
  | Channels
  | Volume
  | Balance
  | Switches
  | Position
  | Text
  | Equalizer
  | Equalizer_strip
  | Playlist

type colors = {
  normal : Guitype.Color.t;
  current : Guitype.Color.t;
  background : Guitype.Color.t;
  selected : Guitype.Color.t;
}

type visual = {
  ground : Guitype.Picture.t;
  bar : Guitype.Picture.t;
  peak : Guitype.Color.t;
  wave : Guitype.Color.t list;
}

type t = {
  colors : colors;
  visual : visual;
  pictures : sheet -> Guitype.Picture.t;
  frame : Guitype.Picture.t option;
}

type error = [ `Skin of [ `Unreadable | `Too_large | `Lacks of string ] ]

let error_to_string : error -> string = function
  | `Skin `Unreadable -> "The file is not a skin."
  | `Skin `Too_large -> "The skin is too large."
  | `Skin (`Lacks name) -> Printf.sprintf "The skin has no %s." name

let max_file = 16 * 1024 * 1024
let max_unpacked = 16 * 1024 * 1024

(* A sheet's file, and others that do where a skin lacks it. *)
let files = function
  | Main -> [ "main.bmp" ]
  | Titlebar -> [ "titlebar.bmp" ]
  | Buttons -> [ "cbuttons.bmp" ]
  | Numbers -> [ "numbers.bmp"; "nums_ex.bmp" ]
  | Status -> [ "playpaus.bmp" ]
  | Channels -> [ "monoster.bmp" ]
  | Volume -> [ "volume.bmp" ]
  | Balance -> [ "balance.bmp"; "volume.bmp" ]
  | Switches -> [ "shufrep.bmp" ]
  | Position -> [ "posbar.bmp" ]
  | Text -> [ "text.bmp" ]
  | Equalizer -> [ "eqmain.bmp" ]
  | Equalizer_strip -> [ "eq_ex.bmp" ]
  | Playlist -> [ "pledit.bmp" ]

let colors_file = "pledit.txt"
let visual_file = "viscolor.txt"
let frame_file = "gen.bmp"

let color text =
  let text = String.trim text in
  let digits =
    if String.starts_with ~prefix:"#" text then
      String.sub text 1 (String.length text - 1)
    else text
  in
  if String.length digits <> 6 then None
  else
    Option.map
      (fun packed ->
        Guitype.Color.rgb
          ~red:((packed lsr 16) land 0xff)
          ~green:((packed lsr 8) land 0xff)
          ~blue:(packed land 0xff))
      (int_of_string_opt ("0x" ^ digits))

(* Winamp's, for a skin that names none. *)
let winamp =
  let rgb red green blue = Guitype.Color.rgb ~red ~green ~blue in
  {
    normal = rgb 0 255 0;
    current = rgb 255 255 255;
    background = rgb 0 0 0;
    selected = rgb 0 0 198;
  }

let read_colors text =
  let named =
    List.filter_map
      (fun line ->
        Option.bind (String.index_opt line '=') (fun i ->
            Option.map
              (fun color ->
                ( String.lowercase_ascii (String.trim (String.sub line 0 i)),
                  color ))
              (color (String.sub line (i + 1) (String.length line - i - 1)))))
      (String.split_on_char '\n' text)
  in
  let get name ~default = Option.value (List.assoc_opt name named) ~default in
  {
    normal = get "normal" ~default:winamp.normal;
    current = get "current" ~default:winamp.current;
    background = get "normalbg" ~default:winamp.background;
    selected = get "selectedbg" ~default:winamp.selected;
  }

let visual_width = 76
let visual_height = 16
let bar_width = 3

(* viscolor.txt's, and Winamp's own for a skin with none: the ground, its
   dots, a bar from its top, a wave from its middle out, and a peak. *)
let winamp_visual =
  List.map
    (fun (red, green, blue) -> Guitype.Color.rgb ~red ~green ~blue)
    [
      (0, 0, 0);
      (24, 33, 41);
      (239, 49, 16);
      (206, 41, 16);
      (214, 90, 0);
      (214, 102, 0);
      (214, 115, 0);
      (198, 123, 8);
      (222, 165, 24);
      (214, 181, 33);
      (189, 222, 41);
      (148, 222, 33);
      (41, 206, 16);
      (50, 190, 16);
      (57, 181, 16);
      (49, 156, 8);
      (41, 148, 0);
      (24, 132, 8);
      (255, 255, 255);
      (214, 214, 222);
      (181, 189, 189);
      (160, 170, 175);
      (148, 156, 165);
      (150, 150, 150);
    ]

let read_visual text =
  let part text =
    match int_of_string_opt (String.trim text) with
    | Some n when n >= 0 && n <= 255 -> Some n
    | Some _ | None -> None
  in
  List.filter_map
    (fun line ->
      let line =
        Option.fold (String.index_opt line '/') ~none:line ~some:(fun stop ->
            String.sub line 0 stop)
      in
      match List.filter_map part (String.split_on_char ',' line) with
      | red :: green :: blue :: _ -> Some (Guitype.Color.rgb ~red ~green ~blue)
      | [] | [ _ ] | [ _; _ ] -> None)
    (String.split_on_char '\n' text)

let visual_of given =
  let all = Array.of_list winamp_visual in
  List.iteri
    (fun i color -> if i < Array.length all then all.(i) <- color)
    given;
  let picture width color =
    let b = Buffer.create (width * visual_height * 4) in
    for y = 0 to visual_height - 1 do
      for x = 0 to width - 1 do
        let packed = Guitype.Color.packed all.(color x y) in
        Buffer.add_int32_le b (Int32.of_int (packed lor 0xff000000))
      done
    done;
    Guitype.Picture.make ~width ~height:visual_height (Buffer.contents b)
  in
  {
    ground =
      picture visual_width (fun x y ->
          if x land 1 = 0 && y land 1 = 1 then 1 else 0);
    bar = picture bar_width (fun _x y -> 2 + y);
    wave = Array.to_list (Array.sub all 18 5);
    peak = all.(23);
  }

(* A skin's files are found by their names, in any case and folder. *)
let name_of member =
  let path = Zipc.Fpath.ensure_unix (Zipc.Member.path member) in
  String.lowercase_ascii (Filename.basename path)

(* Only what is used is unpacked, and never more than its entry says, which
   zipc holds it to. *)
let pictures archive =
  let wanted =
    colors_file :: visual_file :: frame_file
    :: List.concat_map files
         [
           Main;
           Titlebar;
           Buttons;
           Numbers;
           Status;
           Channels;
           Volume;
           Balance;
           Switches;
           Position;
           Text;
           Equalizer;
           Equalizer_strip;
           Playlist;
         ]
  in
  let members =
    Zipc.fold
      (fun member members ->
        match Zipc.Member.kind member with
        | File file when List.exists (String.equal (name_of member)) wanted ->
            (name_of member, file) :: members
        | File _ | Dir -> members)
      archive []
  in
  let size =
    List.fold_left
      (fun size (_, file) -> size + Zipc.File.decompressed_size file)
      0 members
  in
  let unpacked file = Result.to_option (Zipc.File.to_binary_string file) in
  if size > max_unpacked then Error (`Skin `Too_large)
  else
    let colors =
      Option.map read_colors
        (Option.bind (List.assoc_opt colors_file members) unpacked)
    in
    let visual =
      Option.map read_visual
        (Option.bind (List.assoc_opt visual_file members) unpacked)
    in
    Ok
      ( Option.value colors ~default:winamp,
        visual_of (Option.value visual ~default:[]),
        List.filter_map
          (fun (name, file) ->
            match unpacked file with
            | None -> None
            | Some data -> (
                match Bmp.decode data with
                | Ok picture -> Some (name, picture)
                | Error (`Bmp _) -> None))
          members )

let find pictures sheet =
  List.find_map (fun name -> List.assoc_opt name pictures) (files sheet)

let ( let* ) = Result.bind

let read ?base data =
  if String.length data > max_file then Error (`Skin `Too_large)
  else
    match Zipc.of_binary_string data with
    | Error (_ : string) -> Error (`Skin `Unreadable)
    | Ok archive ->
        let* colors, visual, pictures = pictures archive in
        if List.is_empty pictures then Error (`Skin `Unreadable)
        else
          let get sheet =
            match (find pictures sheet, base) with
            | Some picture, _ -> Ok picture
            | None, Some base -> Ok (base.pictures sheet)
            | None, None ->
                Error (`Skin (`Lacks (String.concat " or " (files sheet))))
          in
          let* main = get Main in
          let* titlebar = get Titlebar in
          let* buttons = get Buttons in
          let* numbers = get Numbers in
          let* status = get Status in
          let* channels = get Channels in
          let* volume = get Volume in
          let* balance = get Balance in
          let* switches = get Switches in
          let* position = get Position in
          let* text = get Text in
          let* equalizer = get Equalizer in
          let* equalizer_strip = get Equalizer_strip in
          let* playlist = get Playlist in
          let sheets = function
            | Main -> main
            | Titlebar -> titlebar
            | Buttons -> buttons
            | Numbers -> numbers
            | Status -> status
            | Channels -> channels
            | Volume -> volume
            | Balance -> balance
            | Switches -> switches
            | Position -> position
            | Text -> text
            | Equalizer -> equalizer
            | Equalizer_strip -> equalizer_strip
            | Playlist -> playlist
          in
          Ok
            {
              colors;
              visual;
              pictures = sheets;
              frame = List.assoc_opt frame_file pictures;
            }

let make ?(visual = []) colors pictures =
  { colors; visual = visual_of visual; pictures; frame = None }

let colors t = t.colors
let visual t = t.visual
let frame t = t.frame
let picture t sheet = t.pictures sheet

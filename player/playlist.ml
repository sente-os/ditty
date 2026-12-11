module Places = Set.Make (Int)

type song = { path : string; title : string; seconds : int option }

type t = {
  songs : song array;
  current : int option;
  selected : Places.t;
  anchor : int option; (* What a selection is extended from. *)
  played : int list; (* Before the current one, the last first. *)
}

let empty =
  {
    songs = [||];
    current = None;
    selected = Places.empty;
    anchor = None;
    played = [];
  }

let of_path path =
  {
    path;
    title =
      (if Station.is_address path then Station.address_name path
       else Filename.remove_extension (Filename.basename path));
    seconds = None;
  }

let length t = Array.length t.songs
let holds t place = place >= 0 && place < length t
let song t place = if holds t place then Some t.songs.(place) else None
let current t = t.current

let add paths t =
  {
    t with
    songs = Array.append t.songs (Array.of_list (List.map of_path paths));
  }

(* As many as anyone would go back through. *)
let most_played = 200

let play place t =
  if not (holds t place) then t
  else
    match t.current with
    | Some current when current <> place ->
        {
          t with
          current = Some place;
          played = List.take most_played (current :: t.played);
        }
    | Some _ | None -> { t with current = Some place }

let go_back t =
  match t.played with
  | place :: played -> Some { t with current = Some place; played }
  | [] -> None

let described ~path ~title ~seconds t =
  let describe song =
    if String.equal song.path path then
      { song with title; seconds = Some seconds }
    else song
  in
  { t with songs = Array.map describe t.songs }

let called name ~path t =
  let call song =
    if String.equal song.path path then { song with title = name } else song
  in
  { t with songs = Array.map call t.songs }

let is_selected t place = Places.mem place t.selected

let select place t =
  {
    t with
    selected = (if holds t place then Places.singleton place else Places.empty);
    anchor = (if holds t place then Some place else None);
  }

let toggle place t =
  if not (holds t place) then t
  else
    let change = if is_selected t place then Places.remove else Places.add in
    { t with selected = change place t.selected; anchor = Some place }

let extend place t =
  if not (holds t place) then t
  else
    let anchor = Option.value t.anchor ~default:place in
    let from = Int.min anchor place in
    let count = abs (anchor - place) + 1 in
    {
      t with
      selected = Places.of_list (List.init count (fun i -> from + i));
      anchor = Some anchor;
    }

let select_all t =
  { t with selected = Places.of_list (List.init (length t) Fun.id) }

let selected t = Places.min_elt_opt t.selected

let move_selection by t =
  let place =
    match (selected t, t.current) with
    | Some place, _ -> place + by
    | None, Some place -> place
    | None, None -> 0
  in
  select (Int.max 0 (Int.min (length t - 1) place)) t

let select_none t = { t with selected = Places.empty }

let invert_selection t =
  { t with selected = Places.diff (select_all t).selected t.selected }

let places t = List.init (length t) Fun.id

(* The songs at these places, in this order. *)
let arranged places t =
  let now = Hashtbl.create (length t) in
  List.iteri (fun i place -> Hashtbl.replace now place i) places;
  let placed place = Hashtbl.find_opt now place in
  {
    songs = Array.of_list (List.filter_map (song t) places);
    current = Option.bind t.current placed;
    selected = Places.filter_map placed t.selected;
    anchor = Option.bind t.anchor placed;
    played = List.filter_map placed t.played;
  }

let insert place paths t =
  let before = length t in
  let place = Int.max 0 (Int.min before place) in
  let whole = add paths t in
  let part from count = List.init count (fun i -> from + i) in
  arranged
    (part 0 place
    @ part before (length whole - before)
    @ part place (before - place))
    whole

let move_selected by t =
  match (Places.min_elt_opt t.selected, Places.max_elt_opt t.selected) with
  | Some first, Some last ->
      let by = Int.max (-first) (Int.min (length t - 1 - last) by) in
      let[@tail_mod_cons] rec fill place others =
        if place >= length t then []
        else if is_selected t (place - by) then
          (place - by) :: fill (place + 1) others
        else
          match others with
          | [] -> []
          | other :: others -> other :: fill (place + 1) others
      in
      let others =
        List.filter (fun place -> not (is_selected t place)) (places t)
      in
      arranged (fill 0 others) t
  | None, _ | _, None -> t

let find words t =
  let words =
    List.filter
      (fun word -> not (String.equal word ""))
      (String.split_on_char ' ' (String.lowercase_ascii words))
  in
  let matches ({ path; title; _ } : song) =
    let name = String.lowercase_ascii (title ^ " " ^ Filename.basename path) in
    List.for_all (fun word -> Option.is_some (Cover.find word name)) words
  in
  List.filter_map
    (fun place ->
      match song t place with
      | Some song when matches song -> Some (place, song)
      | Some _ | None -> None)
    (places t)

let filter f t =
  arranged
    (List.filter
       (fun place -> Option.fold (song t place) ~none:false ~some:f)
       (places t))
    t

let remove_selected t =
  arranged (List.filter (fun place -> not (is_selected t place)) (places t)) t

let crop t = arranged (List.filter (is_selected t) (places t)) t

let sort key t =
  let keyed =
    Array.to_list (Array.mapi (fun i song -> (key song, i)) t.songs)
  in
  List.stable_sort (fun (a, _) (b, _) -> String.compare a b) keyed
  |> List.map snd
  |> fun order -> arranged order t

let reverse t = arranged (List.rev (places t)) t

let shuffle below t =
  let order = Array.init (length t) Fun.id in
  for i = length t - 1 downto 1 do
    let j = below (i + 1) in
    let a = order.(i) in
    order.(i) <- order.(j);
    order.(j) <- a
  done;
  arranged (Array.to_list order) t

let seconds songs =
  Array.fold_left
    (fun total (song : song) -> total + Option.value song.seconds ~default:0)
    0 songs

let total t = seconds t.songs
let total_selected t = seconds (crop t).songs

let place_of path t =
  Array.find_index (fun (song : song) -> String.equal song.path path) t.songs

let step ~shuffle ~repeat by t =
  let count = length t in
  match (shuffle, t.current) with
  | Some below, Some current when count > 1 ->
      Some ((current + 1 + below (count - 1)) mod count)
  | Some below, None when count > 0 -> Some (below count)
  | (Some _ | None), _ ->
      let place =
        match t.current with Some current -> current + by | None -> 0
      in
      if holds t place then Some place
      else if repeat && count > 0 then Some ((place + count) mod count)
      else None

type repeat = Once | All | One

let next_repeat = function Once -> All | All -> One | One -> Once
let repeats = function All | One -> true | Once -> false

let following ~shuffle ~repeat t =
  match (repeat, t.current) with
  | One, Some _ -> t.current
  | One, None | (Once | All), _ -> step ~shuffle ~repeat:(repeats repeat) 1 t

let to_m3u t =
  String.concat ""
    (List.map
       (fun song ->
         (if Station.is_address song.path then "#EXTINF:-1," ^ song.title ^ "\n"
          else "")
         ^ song.path ^ "\n")
       (Array.to_list t.songs))

let paths_of_m3u ~folder text =
  List.filter_map
    (fun line ->
      let line = String.trim line in
      if String.equal line "" || String.starts_with ~prefix:"#" line then None
      else if Station.is_address line then Some line
      else if Filename.is_relative line then Some (Filename.concat folder line)
      else Some line)
    (String.split_on_char '\n' text)

let stations_of_m3u text =
  let rec read called found = function
    | [] -> List.rev found
    | line :: lines ->
        let line = String.trim line in
        if String.starts_with ~prefix:"#EXTINF:" line then
          let name =
            Option.map
              (fun at -> String.sub line (at + 1) (String.length line - at - 1))
              (String.index_opt line ',')
          in
          read name found lines
        else if String.starts_with ~prefix:"#" line then read called found lines
        else
          let found =
            match called with
            | Some name
              when Station.is_address line && not (String.equal name "") ->
                (line, name) :: found
            | Some _ | None -> found
          in
          read None found lines
  in
  read None [] (String.split_on_char '\n' text)

type entry = { best : bool; style : Style.t }
type t = entry list
type error = [ `Pack of [ `Unreadable ] ]

let error_to_string : error -> string = function
  | `Pack `Unreadable -> "The file is not a zip."

(* No preset is larger: zipc unpacks no more than an entry says. *)
let max_preset = 1024 * 1024

let start file ~seed =
  if Zipc.File.decompressed_size file > max_preset then None
  else
    match Zipc.File.to_binary_string file with
    | Error (_ : string) -> None
    | Ok text ->
        Option.map
          (fun preset -> Milkdrop.look (Milkdrop.make ~seed preset))
          (Result.to_option (Preset.of_string text))

let entry member file =
  let path = Zipc.Fpath.ensure_unix (Zipc.Member.path member) in
  if String.equal (Filename.extension path) ".milk" then
    Some
      {
        best = String.equal (Filename.basename (Filename.dirname path)) "Best";
        style =
          {
            name = Filename.remove_extension (Filename.basename path);
            start = start file;
          };
      }
  else None

let of_string data =
  match Zipc.of_binary_string data with
  | Error (_ : string) -> Error (`Pack `Unreadable)
  | Ok archive ->
      Ok
        (List.sort
           (fun a b -> String.compare a.style.name b.style.name)
           (Zipc.fold
              (fun member entries ->
                match Zipc.Member.kind member with
                | Dir -> entries
                | File file -> Option.to_list (entry member file) @ entries)
              archive []))

let styles = List.map (fun { style; _ } -> style)
let best t = styles (List.filter (fun { best; _ } -> best) t)
let all t = styles t

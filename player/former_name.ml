type folders = { settings : string; data : string; cache : string }
type error = [ `Former_name of string ]

let error_to_string : error -> string = function
  | `Former_name why ->
      "What an earlier Ditty kept could not become this one's: " ^ why

(* The last first, as what it kept is the newer. *)
let names = [ "AirAMP"; "Music" ]

(* Each where it was, and where it is now. *)
let places { settings; data; cache } =
  List.concat_map
    (fun name ->
      List.map
        (fun (folder, kept) ->
          ( Filename.concat folder (name ^ kept),
            Filename.concat folder ("Ditty" ^ kept) ))
        [
          (settings, " settings");
          (settings, " playlist.m3u");
          (settings, " visuals");
          (settings, " presets");
          (data, "");
          (cache, "");
        ])
    names

let move folders =
  match
    List.iter
      (fun (before, after) ->
        if Sys.file_exists before && not (Sys.file_exists after) then
          Sys.rename before after)
      (places folders)
  with
  | () -> Ok ()
  | exception Sys_error why -> Error (`Former_name why)

let path folders file =
  List.find_map
    (fun (before, after) ->
      let length = String.length before in
      if String.starts_with ~prefix:(before ^ Filename.dir_sep) file then
        Some (after ^ String.sub file length (String.length file - length))
      else None)
    (places folders)
  |> Option.value ~default:file

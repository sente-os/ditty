(** The skins a person has, files in a folder of Ditty's own. *)

type file = {
  path : string;
  name : string;  (** With its spaces, where its file's has a URL's %20. *)
  id : string;  (** Its MD5 in hexadecimal, as [Museum.skin]'s. *)
}

type error = [ `Skin_folder of string ]

val error_to_string : error -> string

val files : string -> file list
(** Those in the folder, by name. *)

val file_name : string -> string
(** What a skin of any name may be called as a file. *)

val keep : folder:string -> name:string -> string -> (file, [> error ]) result
(** The folder's file of a skin, given what its file holds: one it has already,
    or a new one, whose name is another's only with more after it. *)

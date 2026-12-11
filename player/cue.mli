(** CUE sheets: the songs of an album that is one file. *)

type track = {
  number : int;
  title : string option;
  artist : string option;
  album : string option;
  file : string;  (** As the sheet names it. *)
  from : int;  (** In a CD's frames, 75 a second. *)
  until : int option;  (** Where the next starts. *)
}

val read : string -> track list
(** Of what a sheet's file holds. *)

val name : sheet:string -> int -> string
(** What a playlist calls a sheet's song: the sheet's path and its number. *)

val of_name : string -> (string * int) option
(** The sheet's path and the number, of a name that is such. *)

(** The songs to play, in order: which one plays, and which are selected. *)

type song = {
  path : string;
  title : string;  (** Its file's name until it was read, or a station's. *)
  seconds : int option;
}

type t

val empty : t
val of_path : string -> song
val length : t -> int
val song : t -> int -> song option
val current : t -> int option

val add : string list -> t -> t
(** At the end. *)

val insert : int -> string list -> t -> t
(** At a place, before the song there, or at the end past the last. *)

val play : int -> t -> t
(** The song at a place is the current one, where there is one. *)

val go_back : t -> t option
(** The current song is the one played before it, if any was: before that one
    the one before, and so on. *)

val described : path:string -> title:string -> seconds:int -> t -> t
(** What is known of a song, once read, wherever it is in the list. *)

val called : string -> path:string -> t -> t
(** A station's name, wherever it is in the list. *)

val is_selected : t -> int -> bool

val select : int -> t -> t
(** It alone, or none where there is no song. *)

val toggle : int -> t -> t
(** It too, or not any more. *)

val extend : int -> t -> t
(** From the one last selected alone or toggled to this one. *)

val move_selected : int -> t -> t
(** The selected songs so many places on, as far as all of them can go, as far
    apart as they were. *)

val find : string -> t -> (int * song) list
(** Those whose title or file's name has each word in it, with their places. *)

val select_all : t -> t

val move_selection : int -> t -> t
(** The song so many places from the selected one, or the current, alone. *)

val selected : t -> int option
(** The first. *)

val select_none : t -> t
val invert_selection : t -> t
val remove_selected : t -> t

val crop : t -> t
(** The selected songs alone. *)

val filter : (song -> bool) -> t -> t

val sort : (song -> string) -> t -> t
(** By what it is given of each. *)

val reverse : t -> t

val shuffle : (int -> int) -> t -> t
(** In an order by chance, from numbers below the one it gives. *)

val total : t -> int
(** How long its songs are, in seconds, of those read. *)

val total_selected : t -> int

val place_of : string -> t -> int option
(** The first place a song is at, by its path. *)

val step : shuffle:(int -> int) option -> repeat:bool -> int -> t -> int option
(** The place of the song so many on from the current one, around the ends with
    [repeat]. [shuffle] gives a number below the one it is given, and chooses
    among the others instead. *)

type repeat = Once | All | One  (** The song that plays, over and over. *)

val next_repeat : repeat -> repeat
(** What a click on its button turns to. *)

val repeats : repeat -> bool

val following : shuffle:(int -> int) option -> repeat:repeat -> t -> int option
(** The place of the song that plays when the current one ends: {!step}'s, or
    the same. *)

val to_m3u : t -> string

val paths_of_m3u : folder:string -> string -> string list
(** The songs an M3U names, those with no folder of their own in [folder]. *)

val stations_of_m3u : string -> (string * string) list
(** The stations an M3U names, each its address and its name. *)

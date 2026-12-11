(** What Ditty keeps, from when it was called AirAMP, and Music before. *)

type folders = { settings : string; data : string; cache : string }
(** Where the system keeps every program's. *)

type error = [ `Former_name of string ]

val error_to_string : error -> string

val move : folders -> (unit, [> error ]) result
(** Gives AirAMP's and Music's settings, playlist, presets, skins and covers to
    Ditty, each unless Ditty has its own: once moved, nothing. Done before any
    of them is read or made. *)

val path : folders -> string -> string
(** Where the file that was at a path is, once moved: the path itself, for one
    that was neither's. *)

(** Many of MilkDrop's presets in one file, a zip: those in its folder [Best]
    are worth showing unasked. *)

type t
type error = [ `Pack of [ `Unreadable ] ]

val error_to_string : error -> string
val of_string : string -> (t, [> error ]) result
val best : t -> Style.t list

val all : t -> Style.t list
(** By name, the best too. *)

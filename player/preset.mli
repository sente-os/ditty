(** The equalizer's levels under a name. *)

type t = { name : string; gain : float; bands : float list }

val built_in : t list

val of_eqf : string -> t list
(** The presets a Winamp [.eqf] file holds: none, where it is no such file. *)

val to_eqf : t -> string

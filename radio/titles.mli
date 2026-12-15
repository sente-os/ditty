(** What a station says plays, told between its sound every so many bytes: a
    byte of how long that is, in sixteens, and the text. *)

type t

val create : every:int -> t
(** [every] bytes of sound, or never when it is 0. *)

type part = Sound of string | Says of string

val add : t -> string -> part list
(** What so much more of the stream holds, in order. *)

(** A look for the player, as Winamp 2's skins are: a zip of pictures, each
    holding parts of its windows at places all skins share. *)

(** The pictures of its windows. *)
type sheet =
  | Main
  | Titlebar
  | Buttons
  | Numbers
  | Status
  | Channels
  | Volume
  | Balance
  | Switches
  | Position
  | Text
  | Equalizer
  | Equalizer_strip  (** Its window rolled up. *)
  | Playlist

type colors = {
  normal : Guitype.Color.t;
  current : Guitype.Color.t;
  background : Guitype.Color.t;
  selected : Guitype.Color.t;
}
(** The playlist's, where its songs are words. *)

type visual = {
  ground : Guitype.Picture.t;  (** Behind it, its whole width. *)
  bar : Guitype.Picture.t;  (** A spectrum's, at its tallest. *)
  peak : Guitype.Color.t;
  wave : Guitype.Color.t list;  (** From its middle out. *)
}
(** The display of what is heard, 16 pixels high. *)

type t
type error = [ `Skin of [ `Unreadable | `Too_large | `Lacks of string ] ]

val error_to_string : error -> string

val read : ?base:t -> string -> (t, [> error ]) result
(** The skin a [.wsz] file holds. A picture it lacks, or that cannot be read, is
    [base]'s; without [base] it is an error, as it is for a file that holds
    none. *)

val make :
  ?visual:Guitype.Color.t list -> colors -> (sheet -> Guitype.Picture.t) -> t
(** [visual] are viscolor.txt's colours, in its order: Winamp's, where not
    given. *)

val colors : t -> colors
val visual : t -> visual
val picture : t -> sheet -> Guitype.Picture.t

val frame : t -> Guitype.Picture.t option
(** Its gen.bmp, which frames any other window, where it has one. *)

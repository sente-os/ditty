(** The parts of the small player under Ditty's icon in Deskbar's tray that are
    drawn, as Haiku's MediaPlayer draws its own. *)

type fit = { width : float; height : float }
(** A part's size, in ems. *)

val cover_fit : fit

(** What is beside the song's name. *)
type pictured =
  | Cover of string  (** A picture's file. *)
  | Seen of Guitype.Picture.t  (** A frame of the visualiser. *)
  | No_picture  (** An icon in its place. *)

val cover : pictured -> Guitype.Drawing.size -> 'a Guitype.Drawing.t list
val song_fit : fit

val song :
  title:string ->
  artist:string ->
  left:int option ->
  Guitype.Drawing.size ->
  'a Guitype.Drawing.t list
(** What plays, and how many seconds of it are left. *)

type button = Previous | Play | Stop | Next

val same_button : button -> button -> bool
val transport_fit : fit

val transport :
  playing:bool ->
  pressed:button option ->
  Guitype.Drawing.size ->
  button Guitype.Drawing.t list
(** As wide as the room it has. *)

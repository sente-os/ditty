(** The playlist's window as a skin draws it. *)

type control =
  | Close
  | Shade
  | Add
  | Remove
  | Select
  | Arrange
  | List_file
  | Transport of Face.control  (** One of its small player's. *)
  | Scroll
  | Size
  | Row of int  (** On the window, from the top: there may be no song there. *)

val least_width : int

val width_of : int -> int
(** The width nearest to one, of those a skin's pictures make up. *)

val height_of : rows:int -> int
(** A window's height is such that its sides are whole: for so many rows or a
    few more. *)

val beside_two : int
(** As tall as the main window above the equaliser, as Winamp 2 first opens it:
    its sides whole. *)

val rows : height:int -> int
val control_at : width:int -> height:int -> x:int -> y:int -> control option
val strip_control_at : width:int -> x:int -> y:int -> control option

val row_at : height:int -> y:int -> int
(** The row at [y], or the one nearest. *)

val past : height:int -> y:int -> int
(** Below 0 where [y] is above the rows, above 0 under them. *)

val first_at : height:int -> length:int -> y:int -> int
(** The first row shown when the scroll bar's thumb is held at [y]. *)

val draw :
  Skin.t ->
  Playlist.t ->
  elapsed:int option ->
  width:int ->
  height:int ->
  first:int ->
  Guitype.Pixel_canvas.mark list
(** [first] is the first song shown, and [elapsed] how many seconds of the
    current one were heard. *)

val title_bar : width:int -> Guitype.Pixel_canvas.box

val draw_strip :
  Skin.t -> Playlist.t -> width:int -> Guitype.Pixel_canvas.mark list
(** The window rolled up: the current song, and how long it is. *)

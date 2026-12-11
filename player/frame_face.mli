(** A frame in a skin's look, for a window that shows a picture of its own. *)

type control =
  | Close
  | Full  (** Where a skin draws its second button. *)
  | Inside

val least : int * int
(** A window's smallest width and height. *)

val inside : width:int -> height:int -> Guitype.Pixel_canvas.box
(** What a window of such a size has within its frame. *)

val control_at :
  Skin.t -> width:int -> height:int -> x:int -> y:int -> control option

val grip : width:int -> height:int -> Guitype.Pixel_canvas.box
(** Where it is sized by. *)

val title_bar : width:int -> Guitype.Pixel_canvas.box

val draw :
  Skin.t ->
  title:string ->
  width:int ->
  height:int ->
  Guitype.Pixel_canvas.mark list
(** The frame alone. [title] is in letters and spaces, and left out where the
    skin has no letters to write it in. *)

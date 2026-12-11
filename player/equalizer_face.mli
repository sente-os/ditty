(** The equalizer's window as a skin draws it. *)

type settings = {
  on : bool;
  gain : float;  (** In decibels, from -12 to 12, as each band's. *)
  bands : float list;  (** Ten, the lowest first. *)
}

val flat : settings
val to_string : settings -> string
val of_string : string -> settings option

type control =
  | Close
  | Shade
  | On
  | Auto
  | Presets
  | Gain
  | Band of int
  | Volume
  | Balance

val control_at : shaded:bool -> x:int -> y:int -> control option
(** Shaded, the window is a strip with the player's volume and balance. *)

val slide : control -> y:int -> settings -> settings
(** With the slider held at [y]; what is no slider changes nothing. *)

val value_at : control -> x:int -> float option
(** What the strip's slider would be at, as the player's own is. *)

val title_bar : shaded:bool -> Guitype.Pixel_canvas.box
val draw : Skin.t -> auto:bool -> settings -> Guitype.Pixel_canvas.mark list

val draw_strip :
  Skin.t -> volume:float -> balance:float -> Guitype.Pixel_canvas.mark list

(** The player's window as a skin draws it: what it shows, and what is where in
    it, in the skin's pixels. *)

val width : int

val height : shaded:bool -> int
(** Shaded, the window is rolled up to a strip no taller than its title. *)

type control =
  | Menu
  | Minimize
  | Shade
  | Close
  | Previous
  | Play
  | Pause
  | Stop
  | Next
  | Open
  | Shuffle
  | Repeat
  | Volume
  | Balance
  | Position
  | Equalizer
  | Playlist
  | Visualiser  (** The V at the display's side, as D is the next. *)
  | Double_size
  | Time  (** Which a click turns to what is left, or back. *)
  | Visual  (** Where what is heard is seen. *)

val equal : control -> control -> bool
val control_at : shaded:bool -> x:int -> y:int -> control option

val value_at : shaded:bool -> control -> x:int -> float option
(** What a slider would be at, its thumb's middle at [x]: from 0 to 1, or from
    -1 to 1 for the balance. Nothing for what is no slider. *)

val place : control -> Guitype.Pixel_canvas.box
(** Where a control is on the whole window. Its menu and its minimize button are
    there on the strip too. *)

val title_bar : shaded:bool -> Guitype.Pixel_canvas.box
(** Where the window is dragged by, its buttons left out. *)

type status = Stopped | Playing | Paused

(** What is heard, as it is shown. *)
type heard = Bars of Spectrum.t | Wave of float array

type shown = {
  shaded : bool;
  status : status;
  title : string;
  scroll : int;  (** How far the title has run to the left, in pixels. *)
  time : int option;  (** In whole seconds, below 0 what is left. *)
  position : float option;
      (** From 0 to 1, where there is a song to seek in. *)
  volume : float;  (** From 0 to 1. *)
  balance : float;  (** From -1, the left alone, to 1. *)
  kbps : int option;
  khz : int option;
  stereo : bool option;
  shuffle : bool;
  repeat : bool;
  equalizer : bool;  (** Whether its window is open, as the playlist's. *)
  playlist : bool;
  heard : heard option;  (** None is an empty display. *)
  pressed : control option;
}

val runs : string -> bool
(** Whether a title is too wide for its place, so it runs round. *)

val glyph : char -> int * int
(** The column and the row of a character in a skin's letters, each 5 pixels by
    6; a blank's for one they lack. *)

val text_width : string -> int

val write :
  ?room:int ->
  Skin.t ->
  string ->
  x:int ->
  y:int ->
  Guitype.Pixel_canvas.mark list
(** Text in a skin's letters, as many as [room] holds whole. *)

val draw : Skin.t -> shown -> Guitype.Pixel_canvas.mark list

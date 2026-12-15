(** A shelf of covers, gone through by the pointer or the keys. *)

type 'a cover = {
  title : string;
  picture : string option;
  icon : Guitype.Icon.source option;
  note : string;
  value : 'a;
}

type empty = { title : string; hint : string }

val make :
  covers:'a cover list Guitype.Reactive.accessor ->
  selected:('a -> bool) Guitype.Reactive.accessor ->
  on_select:('a option -> unit) ->
  on_open:('a -> unit) ->
  ?on_delete:('a -> unit) ->
  ?on_end:(unit -> unit) ->
  ?aspect:float Guitype.Reactive.fixed ->
  ?widest:float Guitype.Reactive.fixed ->
  ?empty:empty Guitype.Reactive.accessor ->
  unit ->
  Guitype.View.t
(** The covers in as many columns as fit, a fixed gap apart from the left, as
    Tracker's icons are, what is left over on the right. They are no wider than
    [widest] ems, five columns of covers of [aspect] unless given: a window
    whose pages have covers of several shapes gives each page the same [widest].
*)

val widest : float -> float
(** How wide five columns of covers of the shape are, in ems. *)

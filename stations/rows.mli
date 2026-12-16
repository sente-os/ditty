(** The stations, each a row of its logo, its name, and a star that makes it a
    favorite. Only the rows on the screen are drawn. *)

val make :
  stations:Player.Station.t list Guitype.Reactive.accessor ->
  selected:Player.Station.t option Guitype.Reactive.accessor ->
  playing:Player.Station.t option Guitype.Reactive.accessor ->
  favorite:(Player.Station.t -> bool) Guitype.Reactive.accessor ->
  detail:(Player.Station.t -> string) Guitype.Reactive.accessor ->
  logo:(Player.Station.t -> string option) ->
  on_select:(Player.Station.t -> unit) ->
  on_play:(Player.Station.t -> unit) ->
  on_star:(Player.Station.t -> unit) ->
  on_space:(unit -> unit) ->
  on_end:(unit -> unit) ->
  unit ->
  Guitype.View.t
(** A press selects a station and plays it, as Enter does the one selected.
    [on_end] is called each time there are stations and the last is seen. *)

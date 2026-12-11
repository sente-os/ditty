(** A palette's query, and under it what it found, gone through by the keys
    while the query has them. *)

type 'a item = {
  icon : Guitype.Icon.source;
  name : string;
  detail : string;
  group : string;
  value : 'a;
}

val make :
  icon:Guitype.Icon.source Guitype.Reactive.accessor ->
  hint:string Guitype.Reactive.fixed ->
  query:string Guitype.Reactive.accessor ->
  on_query:(string -> unit) ->
  items:'a item list Guitype.Reactive.accessor ->
  selected:('a -> bool) Guitype.Reactive.accessor ->
  on_select:('a -> unit) ->
  on_open:('a -> unit) ->
  ?on_reveal:('a -> unit) ->
  ?empty:string Guitype.Reactive.accessor ->
  unit ->
  Guitype.View.t

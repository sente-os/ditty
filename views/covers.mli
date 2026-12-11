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
  ?empty:empty Guitype.Reactive.accessor ->
  unit ->
  Guitype.View.t

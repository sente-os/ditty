(** The window where skins and the visualiser's styles are chosen, by their
    pictures: the skins a person has, the Winamp Skin Museum's, and the styles,
    those shown in turn or all. The museum is asked only while it is the page
    shown. *)

type page = Skins | Museum | In_turn | Styles

type skins = {
  folder : string;  (** Where those a person has are kept. *)
  cache : string;  (** Where pictures of skins are, which can be had again. *)
  worn : string option Guitype.Reactive.accessor;
      (** Its file, or none for the built-in one. *)
  wear : string option -> unit;
  load : unit -> unit;  (** Asks for a skin's file, and wears it. *)
}

type styles = {
  all : Visualiser.Style.t list;
  pictures : string;  (** The folder of their pictures, each named as it is. *)
  in_turn : string list Guitype.Reactive.accessor;  (** Their names. *)
  set_in_turn : string list -> unit;
  turns : bool Guitype.Reactive.accessor;
      (** Whether one turns into another by itself. *)
  set_turns : bool -> unit;
  show : Visualiser.Style.t -> unit;
}

val window :
  mono_clock:_ Eio.Time.Mono.t ->
  fetch:(url:string -> string -> (unit, string) result) ->
  page:page ->
  skins ->
  styles ->
  on_drop:(string list -> unit) ->
  on_close:(unit -> unit) ->
  unit
(** Opens it at [page], for as long as its owner lives. [fetch ~url path] waits
    until what is at [url] is in the file [path], whole, or says why it is not.
*)

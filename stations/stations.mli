(** The window radio stations are found in: those of Radio Browser, by genre, by
    country or by what is typed, one's favorites and those last listened to.
    Radio Browser is asked only for what is looked at. *)

type radio = {
  favorites : Player.Station.t list Guitype.Reactive.accessor;
  star : Player.Station.t -> unit;  (** Makes it a favorite, or none. *)
  recent : Player.Station.t list Guitype.Reactive.accessor;
  playing : string option Guitype.Reactive.accessor;
      (** The address of the station that plays or is being reached. *)
  says : string Guitype.Reactive.accessor;
      (** What it says plays, or how it is getting on. *)
  play : Player.Station.t -> unit;
  stop : unit -> unit;
}

val window :
  mono_clock:_ Eio.Time.Mono.t ->
  fetch:(url:string -> string -> (unit, string) result) ->
  ask:(string -> (string, string) result) ->
  cache:string ->
  radio ->
  on_close:(unit -> unit) ->
  unit
(** Opens it, for as long as its owner lives. [ask url] is what is at [url], or
    why it cannot be had; [fetch ~url path] puts it in the file [path]. Logos
    are kept in the folder [cache]. *)

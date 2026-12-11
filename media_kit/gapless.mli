(** What of a file's sound is the song's own: encoders add silence at either
    end, and say how much in the file. *)

type t = {
  skip : int;  (** Samples before the song. *)
  count : int option;  (** How many are the song's, when the file says. *)
}

val whole : t

val of_mp3 : string -> t
(** Given the file from its first frame, after any ID3 tag. *)

val of_mp4 : string -> t
val of_ogg : start:string -> ending:string -> t

val read : string -> t
(** Of the file at a path, by its name's ending. *)

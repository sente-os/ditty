(** The tags a song's file holds, which say what it is: an MP3's ID3 and a FLAC
    file's Vorbis comments, read and written. Other formats' tags are read as
    the Media Kit reads them. *)

type t = {
  title : string;
  artist : string;
  album : string;
  year : string;  (** A year, or a date, as it is written. *)
  track : string;  (** Its number on the album, perhaps of so many. *)
  genre : string;
  comment : string;
}
(** Each in UTF-8, [""] where the file says nothing. *)

val empty : t
val equal : t -> t -> bool

type format = Mp3 | Flac

type file = {
  format : format;
  tags : t;
  sound : int;  (** How many of its bytes are its sound, its tags aside. *)
}

type error = [ `Tag of string ]

val error_to_string : error -> string

val read : string -> (file option, [> error ]) result
(** [read path] is what the file at [path] says of itself if it is an MP3 or a
    FLAC file, and [None] if it is of another format. A field its ID3 version 2
    tag leaves out is its version 1 tag's, if it has one. *)

(** Where the sound is once tags are written. *)
type written =
  | In_place  (** Where it was: the tags fitted the room left for them. *)
  | Sound_moved
      (** Further on, as the tags outgrew their room, which is now larger so
          that the next do not. A song playing from the file does not follow it.
      *)

val write : string -> t -> (written, [> error ]) result
(** [write path tags] writes them into the MP3 or FLAC file at [path] in place
    of what it said, and keeps the rest: its sound, a cover and any other tag.
    An MP3 has an ID3 tag of version 2.3, or 2.4 if its tag was one, and its
    version 1 tag, if it has one, says the same as far as its fields allow. The
    file is written in place, keeping its attributes. A file of another format,
    or whose tags are damaged, is left as it is. *)

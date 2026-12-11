(** A song's cover: the picture in its file, one beside it, or one that a
    catalogue on the web has of it. *)

val embedded : string -> string option
(** The picture, a JPEG or a PNG, in the song at a path: an MP3's, a FLAC's or
    an MP4's. *)

val beside : string -> string list
(** The files in a song's folder that would be its cover, the likeliest first.
*)

type song = { artist : string; title : string }

val song : artist:string option -> title:string -> song
(** As a catalogue has it: without the artist's name in the title, nor what a
    video's says of itself, as "(Official Video)". *)

val musicbrainz : song -> string
(** The URL that asks MusicBrainz, which answers in JSON. *)

val musicbrainz_covers : string -> string list
(** The URLs of the covers of what it answered, at the Cover Art Archive, which
    may have none. *)

val apple : song -> string
(** The URL that asks Apple's catalogue, which answers in JSON. *)

val apple_cover : song -> string -> string option
(** The URL of the cover of the song in what it answered, if it is there. *)

val escaped : string -> string
(** Text as a URL's query holds it. *)

val find : ?from:int -> string -> string -> int option
(** [find text data] is where [text] first is in [data], from [from] on. *)

val read : string -> (string * string) list
(** The tags at the start of an Ogg Vorbis or Opus file, their names in
    capitals: the Media Kit reads none. Those past the end of what is given are
    left out, and of what is no such file there are none. *)

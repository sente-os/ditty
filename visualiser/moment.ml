type t = {
  elapsed : Mtime.Span.t;
  levels : Levels.t;
  left : float array;
  right : float array;
  loudness : float array;
}

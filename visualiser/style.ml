type running = Moment.t -> width:int -> height:int -> Look.t
type t = { name : string; start : seed:int -> running option }

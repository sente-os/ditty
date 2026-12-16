type next = Sounding of int | Length | Saying of int * Buffer.t
type t = { every : int; mutable next : next }
type part = Sound of string | Says of string

let create ~every = { every; next = Sounding every }

let until_nul text =
  match String.index_opt text '\000' with
  | Some at -> String.sub text 0 at
  | None -> text

let add t more =
  let size = String.length more in
  let rec go from parts =
    if from >= size then List.rev parts
    else
      match t.next with
      | Sounding _ when t.every <= 0 ->
          go size (Sound (String.sub more from (size - from)) :: parts)
      | Sounding left ->
          let taken = Int.min left (size - from) in
          t.next <- (if taken = left then Length else Sounding (left - taken));
          go (from + taken) (Sound (String.sub more from taken) :: parts)
      | Length ->
          t.next <-
            (match 16 * Char.code more.[from] with
            | 0 -> Sounding t.every
            | length -> Saying (length, Buffer.create length));
          go (from + 1) parts
      | Saying (left, said) ->
          let taken = Int.min left (size - from) in
          Buffer.add_substring said more from taken;
          if taken < left then (
            t.next <- Saying (left - taken, said);
            go (from + taken) parts)
          else (
            t.next <- Sounding t.every;
            match until_nul (Buffer.contents said) with
            | "" -> go (from + taken) parts
            | text -> go (from + taken) (Says text :: parts))
  in
  go 0 []

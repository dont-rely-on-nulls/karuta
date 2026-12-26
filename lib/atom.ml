(** [swap a f] updates [a] using [f] atomically.

    @param a Atomic value to be updated.
    @param f Update function.
    @return atom has been updated atomically. *)
let rec swap a f =
  let v = Atomic.get a in
  if Atomic.compare_and_set a v (f v) then () else swap a f

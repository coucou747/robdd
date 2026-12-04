type result = {
  maxima : Z.t option array;
  fireable : bool array;
  markings : Z.t option array list;
  expanded : int;
}

val analyze : check:(unit -> unit) -> Petri.t -> result
val maximum_sum : result -> int list -> Z.t option

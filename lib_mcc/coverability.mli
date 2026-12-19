(** Karp-Miller coverability summaries; [None] maxima denote unbounded coordinates. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

type result = {
  maxima : Z.t option array;
  fireable : bool array;
  markings : Z.t option array list;
  expanded : int;
}

(** Compute analyze using the checked coverability representation. *)
val analyze : check:(unit -> unit) -> Petri.t -> result

(** Compute maximum sum for the supplied representation. *)
val maximum_sum : result -> int list -> Z.t option

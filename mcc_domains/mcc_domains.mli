(** Limit a phase to the requested worker count, available domains and jobs.
    A phase called from another parallel phase runs sequentially. *)
val count : workers:int -> jobs:int -> int

(** Compute indexed results in parallel. The calling domain runs lane zero.
    The callback may run concurrently. All domains are joined before return
    or before re-raising a worker exception. *)
val init : workers:int -> int -> (int -> 'a) -> 'a array

(** Run an indexed callback with the same scheduling and exception rules. *)
val iter : workers:int -> int -> (int -> unit) -> unit

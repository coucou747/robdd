(** Schedule property slices under time, work and resident-memory limits. Timeouts are durations
    in seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type failure = Time | Work | Memory
exception Slice of failure

(** Observe completed scheduling passes. The callback runs after all property
    slices have unwound, so certified feedback can request a new preparation. *)
val with_pass_observer : (unit -> unit) -> (unit -> 'a) -> 'a

(** Run the enclosing observer first, then the additional observer. *)
val with_additional_pass_observer : (unit -> unit) -> (unit -> 'a) -> 'a

(** Read the process's resident memory usage in bytes. *)
val resident_bytes : unit -> int

(** Combine injected byte readings. Only a declared dedicated cgroup participates. *)
val memory_sampler : resident:(unit -> int) -> cgroup:(unit -> int) option -> unit -> int

(** Create a byte sampler using process RSS by default. [MCC_MEMORY_CGROUP]
    declares a dedicated cgroup directory; then take the maximum of its
    [memory.current] and process RSS. Inherited shared groups are ignored. *)
val memory_reader : unit -> unit -> int

(** Execute this module's solving stage using the supplied model, context and callbacks. *)
val solve :
  ?retry_work:bool ->
  ?wide_slices:bool ->
  ?work_fallback:(check:(unit -> unit) -> 'a -> 'b) ->
  check:(unit -> unit) ->
  deadline:float ->
  memory:int ->
  reclaim:(unit -> unit) ->
  defer:('a -> int -> failure -> unit) ->
  ('a * 'b option) list -> (check:(unit -> unit) -> 'a -> 'b) -> 'b list

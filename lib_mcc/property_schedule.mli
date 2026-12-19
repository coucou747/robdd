(** Schedule property slices under time, work and resident-memory limits. Timeouts are durations
    in seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type failure = Time | Work | Memory
exception Slice of failure

(** Read the process's resident memory usage in bytes. *)
val resident_bytes : unit -> int

(** Create a resident-memory sampler; readings are in bytes. *)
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

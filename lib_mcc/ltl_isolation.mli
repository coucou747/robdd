(** Run temporal workers in isolated directories under caller budgets. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type failure =
    Time
  | Memory
  | Variable_limit of string
  | Unsupported of string
  | Error of string

(** Apply with directory while retaining the surrounding solver context. *)
val with_directory : (string -> 'a) -> 'a

(** Run a child solver and collect its structured status and diagnostics. *)
val supervise :
  check:(unit -> unit) ->
  deadline:float ->
  memory:int ->
  directory:string ->
  ?on_progress:(unit -> unit) ->
  string list -> (Unix.process_status, failure) Result.t

(** Run the supplied property work according to the module's budget and ordering policy. *)
val schedule :
  check:(unit -> unit) ->
  deadline:float ->
  generation:(unit -> 'a) ->
  pending:(unit -> 'b list) ->
  attempt:(round:int -> generation:'a -> until:float -> 'b -> failure option) ->
  ('b * failure) list

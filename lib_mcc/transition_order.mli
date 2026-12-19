(** Deterministic transition-support ordering reports. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

type report = {
  transitions : int;
  incidences : int;
  initial_span : int;
  final_span : int;
  iterations : int;
  comparisons : int;
  comparison_span_before : int;
  comparison_span_after : int;
  comparison_candidate : (int * int) option;
}

(** Measure the supplied ordering's support span. *)
val span : check:(unit -> unit) -> int -> int list list -> int array -> int

(** Return a deterministic order using the module's scheduling or support criteria. *)
val order :
  ?check:(unit -> unit) ->
  ?comparisons:(int list * int) list ->
  ?comparison_order:string ->
  keys:String.t array ->
  supports:int array array -> unit -> int array * report

(** Interleave bit coordinates according to the supplied order. *)
val bit_interleave : int array -> int array -> (int * int) list

(** Serialize the ordering report as JSON. *)
val report_json :
  report ->
  [> `Assoc of (string * [> `Int of int | `String of string ]) list ]

(** Persist progress, exact metrics and property answers. Functions may write progress files. *)

(** Return the destination coordinate or component of the supplied transfer. *)
val destination : string -> string option

(** Persist a named progress document. *)
val write : string -> Yojson.Safe.t -> unit

(** Append one durable JSON value to a run-scoped JSONL journal. Filesystem
    errors are ignored so diagnostics cannot replace the solver's failure. *)
val append_jsonl : string -> Yojson.Safe.t -> unit

(** Append a terminal solver failure to the CTL deadline journal. *)
val journal_failure : string -> string -> unit
type answers = {
  path : string;
  input : (string * Yojson.Safe.t) list;
  mutable verdicts : (string * Yojson.Safe.t) list;
  mutable metrics : (string * Yojson.Safe.t) list;
}

(** Return the answers already established by this computation. *)
val answers : answers option ref

(** Initialize persistent partial-answer tracking for the supplied property identifiers. *)
val start_answers : (string * Yojson.Safe.t) list -> unit

(** Apply with verdict observer while retaining the surrounding solver context. *)
val with_verdict_observer :
  (string * Yojson.Safe.t -> unit) -> (unit -> 'a) -> 'a

(** Add an observer without hiding the caller's certified-result collector. *)
val with_additional_verdict_observer :
  (string * Yojson.Safe.t -> unit) -> (unit -> 'a) -> 'a

(** Apply without answers while retaining the surrounding solver context. *)
val without_answers : (unit -> 'a) -> 'a

(** Read the currently retained partial answers. *)
val answer_snapshot : unit -> (string * Yojson.Safe.t) list

(** Return or publish the established examination verdict. *)
val verdict : string * Yojson.Safe.t -> unit

(** Apply with metric transform while retaining the surrounding solver context. *)
val with_metric_transform :
  (string -> Yojson.Safe.t -> Yojson.Safe.t) -> (unit -> 'a) -> 'a

(** Persist a metric whose value has been established exactly. *)
val exact_metric : string -> Yojson.Safe.t -> unit

(** Persist the final answers from a completed solver result. *)
val complete_answers : [> `Assoc of (string * Yojson.Safe.t) list ] -> unit

(** Serialize Table backend operation and memory counters. *)
val table_statistics :
  ('a * ('b * 'c) list) list ->
  ('a * 'd) list ->
  (string *
   [> `Assoc of
        (string *
         [> `Assoc of
              ('a * [> `Assoc of ('b * [> `Int of 'c ]) list | `Int of 'd ])
              list ])
        list ])
  list

(** Apply with table statistics while retaining the surrounding solver context. *)
val with_table_statistics :
  (unit -> (string * Yojson.Safe.t) list) -> (unit -> 'a) -> 'a

(** Return backend diagnostics suitable for a failed attempt. *)
val table_failure_fields : unit -> (string * Yojson.Safe.t) list

(** Atomic checkpoints at phase changes and selected exploration rounds. A killed worker may
    leave diagnostics, but only its final result can establish SOLVED. *)
val create :
  ?filename:string ->
  started:float ->
  unit ->
  ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit

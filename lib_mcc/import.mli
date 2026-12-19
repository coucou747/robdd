(** Import MCC inputs and their catalogue metadata. *)

(** Apply with pt while retaining the surrounding solver context. *)
val with_pt :
  ?native_unfolder:string ->
  ?factor_reads:bool ->
  ?empty_places:string list ->
  ?dead_events:string list ->
  string ->
  string option ->
  Config.t ->
  (string ->
   string option ->
   Property.formula option ->
   ([> `Assoc of (string * Yojson.Safe.t) list ] as 'a)) ->
  'a

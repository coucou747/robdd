(** Import MCC inputs and their catalogue metadata. *)

(** Convert while retaining original obligations. The default native worker
    follows [MCC_NATIVE_WORKER], otherwise the companion [bin/mcc.exe],
    independently of the working directory. *)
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

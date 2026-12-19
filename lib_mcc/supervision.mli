(** Supervise a solver subprocess and collect its result. *)

(** Run an isolated fresh worker and return its complete resource/status record. The campaign
    driver additionally requires a delegated memory cgroup. *)
val run : executable:string -> string list -> Yojson.Safe.t

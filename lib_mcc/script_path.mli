(** Resolve an internal resource using [MCC_SCRIPT_DIR], otherwise the scripts
    directory beside the executable directory. Independent of the working directory. *)
val resolve : string -> string

(** Find the MCC native worker in the sibling [bin] directory. Library callers
    with a different installation layout may pass [native_unfolder] explicitly. *)
val worker : unit -> string

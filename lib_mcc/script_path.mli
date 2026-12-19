(** Resolve an internal resource using [MCC_SCRIPT_DIR], otherwise the scripts
    directory beside the executable directory. Independent of the working directory.
    Raises [Status.Error] with a diagnostic path if the script is absent. *)
val resolve : string -> string

(** Use [MCC_NATIVE_WORKER] when supplied, otherwise find the native worker
    in the sibling [bin] directory. Library callers
    with a different installation layout may pass [native_unfolder] explicitly. *)
val worker : unit -> string

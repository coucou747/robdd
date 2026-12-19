(** Liveness certificates for colored resource families. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

module M = Colored_pnml.Model
exception Shape_mismatch

(** Reject inputs that do not satisfy the module's supported structural conditions. *)
val require : bool -> unit

(** Check the certificate for reset pairs before reporting a result. *)
val prove_reset_pairs :
  check:(unit -> unit) ->
  timeout:float ->
  M.t ->
  [> `Assoc of
       (string *
        [> `List of
             [> `Assoc of
                  (string *
                   [> `List of [> `List of [> `Int of int ] list ] list
                    | `String of string ])
                  list
              | `List of [> `String of string ] list ]
             list
         | `String of string ])
       list ]
  option

(** Attempt the module's certified proof procedure; publish only established conclusions. *)
val prove :
  check:(unit -> unit) ->
  M.t ->
  [> `Assoc of (string * [> `Int of int | `String of string ]) list ] option

(** Encode original markings and reconstruct replayable symbolic paths. Timeouts are durations
    in seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Encode equality between an original place token count and an exact value. *)
      val token_value :
        Symbolic_model.Make(B).model -> int -> Z.t -> B.t

      (** Encode a marking in original Petri coordinates. *)
      val marking : Symbolic_model.Make(B).model -> Z.t array -> B.t

      (** Return a model with the replacement seed intersected with its valid domain. *)
      val with_initial :
        Symbolic_model.Make(B).model ->
        B.t -> Symbolic_model.Make(B).model

      (** Reconstruct a firing path and original markings; [None] means no path was
          reconstructed under the supplied conditions. *)
      val witness :
        ?check:(unit -> unit) ->
        ?allow_incomplete:bool ->
        Symbolic_model.Make(B).model ->
        reached:B.t -> target:B.t -> (string list * Z.t array list) option

      (** Compare unsigned little-endian symbolic bits with an exact integer bound. *)
      val bits_le : B.t array -> Z.t -> B.t

      (** Add little-endian bit vectors at the requested width, including the input carry. *)
      val add_bits : int -> B.t array -> B.t array -> B.t -> B.t array

      (** Multiply a little-endian bit vector by an exact integer coefficient at the requested
          width. *)
      val multiply_bits : int -> B.t array -> Z.t -> B.t array
    end

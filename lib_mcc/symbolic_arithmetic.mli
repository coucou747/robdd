(** Shared ROBDD arithmetic with exact integer constants. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Encode an exact constant in little-endian bit order. *)
      val constant_bits : int -> Z.t -> B.t array

      (** Compare unsigned little-endian symbolic bit vectors. *)
      val compare_unsigned :
        check:(unit -> unit) -> B.t array -> B.t array -> B.t

      (** Compare unsigned little-endian symbolic bits with an exact integer bound. *)
      val bits_le : ?conjoin:(B.t -> B.t -> B.t) -> B.t array -> Z.t -> B.t

      (** Add little-endian bit vectors at the requested width, including the input carry. *)
      val add_bits :
        ?conjoin:(B.t -> B.t -> B.t) ->
        int -> B.t array -> B.t array -> B.t -> B.t array

      (** Multiply a little-endian bit vector by an exact integer coefficient at the requested
          width. *)
      val multiply_bits :
        ?conjoin:(B.t -> B.t -> B.t) -> int -> B.t array -> Z.t -> B.t array

      (** Divide an unsigned symbolic bit vector by an exact positive divisor. *)
      val divide_bits : B.t array -> Z.t -> B.t array * B.t

      (** Compute affine numerator using the checked symbolic arithmetic representation. *)
      val affine_numerator :
        ?conjoin:(B.t -> B.t -> B.t) ->
        Z.t array ->
        B.t array Symbolic_layout.Deferred.state ref array ->
        Z.t * (int * Z.t) list * 'a -> B.t array * B.t

      (** Encode a signed affine numerator comparison with its sign condition. *)
      val signed_le :
        ?conjoin:(B.t -> B.t -> B.t) -> B.t array -> B.t -> Z.t -> B.t

      (** Compile a weighted inequality by branching on its predicates in variable order. Its
          remaining weight bounds prune thresholds and the suffix gcd merges thresholds that
          describe the same comparison. *)
      val weighted_le :
        ?report:(int -> unit) ->
        ?conjoin:(B.t -> B.t -> B.t) ->
        check:(unit -> unit) -> (B.t * Z.t) array -> Z.t -> B.t option

      (** Construct the certified total-token domain when its representation is supported. *)
      val token_sum_domain :
        check:(unit -> unit) ->
        conjoin:(B.t -> B.t -> B.t) ->
        Symbolic_model.Make(B).model -> Z.t -> B.t option
    end

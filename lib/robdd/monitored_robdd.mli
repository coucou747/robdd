(** Per-instance wall times of public ROBDD calls, including failing calls.
    Internal calls inside [B] are not counted again. C68MT worker CPU time is
    not summed: a parallel operation is timed once at its OCaml boundary.
    Intended for an OCaml caller on one domain. *)
module Make (B:Intf.S) : sig
  include Intf.S with type t=B.t and type var=B.var
    and module VarsSet=B.VarsSet and module VarsMap=B.VarsMap
  type stat = { operation:string; calls:int64; seconds:float }
  val reset : unit -> unit
  val snapshot : unit -> stat list
end

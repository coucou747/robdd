  type t = int * int
  let compare = Stdlib.compare
  let equal = (=)
  let pp f (row, col) = Format.fprintf f "(%d,%d)" row col

(* Un ordre dense, stable et inversé, fixé pour un échiquier donné. *)
module Indexed (Size : sig val size : int end) = struct
  type nonrec t = t
  let compare = compare
  let equal = equal
  let pp = pp
  let size = Size.size
  let () =
    if size <= 0 || size > 46340 then
      invalid_arg "Échiquier : taille invalide pour les indices C"
  let index (row, col) =
    if row < 0 || row >= size || col < 0 || col >= size then
      invalid_arg "Échiquier : case hors limites";
    size * size - 1 - (row * size + col)
end

(* Dynamic programming over signed nodes, with the universe position in the key. *)
module Make (V : Intf.Variable) (N : sig
  type t
  type key
  val key : t -> key
  val view : t -> [ `Terminal of bool | `Node of V.t * t * t ]
end) = struct
  let count vars root =
    let vars=Array.of_list (List.sort V.compare vars) in
    for i=1 to Array.length vars-1 do
      if V.compare vars.(i-1) vars.(i)>=0 then invalid_arg "count_exact: duplicate variables"
    done;
    let cache=Hashtbl.create 256 in
    let rec loop i node =
      match Hashtbl.find_opt cache (N.key node,i) with
      | Some n -> n
      | None ->
        let n=match N.view node with
        | `Terminal false -> Z.zero
        | `Terminal true -> Z.shift_left Z.one (Array.length vars-i)
        | `Node (v,yes,no) ->
          if i=Array.length vars then invalid_arg "count_exact: missing variable";
          let c=V.compare vars.(i) v in
          if c>0 then invalid_arg "count_exact: missing variable"
          else if c=0 then Z.add (loop (i+1) yes) (loop (i+1) no)
          else Z.shift_left (loop (i+1) node) 1
        in Hashtbl.add cache (N.key node,i) n; n
    in Z.to_string (loop 0 root)
end

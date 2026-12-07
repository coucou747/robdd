(* A node is counted once over its own suffix of the variable universe.
   Skipped variables scale edges, rather than creating (node,position) entries. *)
module Make (V : Intf.Variable) (N : sig
  type t
  type key
  val key : t -> key
  val view : t -> [ `Terminal of bool | `Node of V.t * t * t ]
end) = struct
  let count_with_limits ~check ~max_entries vars root =
    let vars=Array.of_list (List.sort V.compare vars) in
    let length=Array.length vars in
    for i=1 to length-1 do
      if V.compare vars.(i-1) vars.(i)>=0 then invalid_arg "count_exact: duplicate variables"
    done;
    let position v =
      let rec search low high =
        if low>=high then invalid_arg "count_exact: missing variable";
        let mid=low+(high-low)/2 in
        let c=V.compare vars.(mid) v in
        if c=0 then mid else if c<0 then search (mid+1) high else search low mid
      in search 0 length
    in
    let cache=Hashtbl.create 256 in
    let rec loop node =
      check ();
      let key=N.key node in
      match Hashtbl.find_opt cache key with
      | Some n -> n
      | None ->
        let n=match N.view node with
        | `Terminal false -> length,Z.zero
        | `Terminal true -> length,Z.one
        | `Node (v,yes,no) ->
          let i=position v in
          let yi,y=loop yes and ni,n=loop no in
          if yi<=i || ni<=i then invalid_arg "count_exact: incompatible node order";
          i,Z.add (Z.shift_left y (yi-i-1)) (Z.shift_left n (ni-i-1))
        in
        if Hashtbl.length cache=max_entries then Hashtbl.reset cache;
        Hashtbl.add cache key n; n
    in
    let i,n=loop root in Z.to_string (Z.shift_left n i)
  let count=count_with_limits ~check:ignore ~max_entries:max_int
end

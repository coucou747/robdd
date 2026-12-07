module Make (Graph : sig
  type t
  type key
  val key : t -> key option
  val children : t -> t * t
end) = struct
  let count_nodes_with_check ~check root =
    let seen = Hashtbl.create 128 in
    let rec visit total = function
      | [] -> total
      | node :: rest ->
        check ();
        match Graph.key node with
        | None -> visit total rest
        | Some key when Hashtbl.mem seen key -> visit total rest
        | Some key ->
            Hashtbl.add seen key ();
            let yes,no = Graph.children node in
            visit (total+1) (yes::no::rest)
    in
    visit 0 [root]
  let count_nodes=count_nodes_with_check ~check:ignore
end

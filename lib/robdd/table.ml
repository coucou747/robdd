(* Les fonctions de six variables au plus tiennent dans une table de vérité.
   Le bit i correspond à l'affectation décrite par les bits de i, dans l'ordre
   de la liste de variables. La table est répétée si elle utilise moins de six
   variables. Les ROBDD plus grands restent des graphes à liens complémentés. *)
module Make (Var : Intf.Variable) : Intf.S with type var = Var.t = struct
  module Core = Complemented_core.Make(Var)
  module VarsSet = Core.VarsSet
  module VarsMap = Core.VarsMap

  type var = Var.t
  type t = Int64 of var list * int64 | Tree of Core.t

  let count_nodes = function Int64 _ -> 0 | Tree bdd -> Core.count_nodes bdd

  let table_bit table i =
    Int64.logand table (Int64.shift_left 1L i) <> 0L

  (* Développe une table en nœuds canoniques, pour les opérations mixtes et
     celles qui parcourent ou transforment un graphe. *)
  let to_core = function
    | Tree bdd -> bdd
    | Int64 (vars, table) ->
        let rec build vars index bit = match vars with
          | [] -> if table_bit table index then Core.t else Core.f
          | v :: rest ->
              let iftrue = build rest (index lor bit) (bit lsl 1) in
              let iffalse = build rest index (bit lsl 1) in
              Core.linkt v iftrue iffalse
        in build vars 0 1

  (* Ne parcourt pas davantage le graphe dès que le support dépasse six
     variables. Le cache évite de revisiter les sous-graphes partagés. *)
  let of_core bdd =
    let seen = Hashtbl.create Util.hashtbl_size in
    let rec support vars node =
      if VarsSet.cardinal vars > 6 then vars else
      match node with
      | Core.True -> vars
      | Core.Tree (id, v, iftrue, _, iffalse) ->
          if Hashtbl.mem seen id then vars else begin
            Hashtbl.add seen id ();
            let vars = VarsSet.add v vars in
            let vars = support vars iftrue in
            support vars iffalse
          end
    in
    let vars = support VarsSet.empty bdd.Core.t in
    if VarsSet.cardinal vars > 6 then Tree bdd else
    let vars = VarsSet.elements vars in
    let table = ref 0L in
    for i = 0 to 63 do
      let rec get v bit = function
        | [] -> false
        | x :: rest ->
            if Var.equal v x then i land bit <> 0
            else get v (bit lsl 1) rest
      in
      if Core.fetch (fun v -> get v 1 vars) bdd then
        table := Int64.logor !table (Int64.shift_left 1L i)
    done;
    Int64 (vars, !table)

  let t = Int64 ([], Int64.minus_one)
  let f = Int64 ([], 0L)
  let not' = function
    | Int64 (vars, table) -> Int64 (vars, Int64.lognot table)
    | Tree bdd -> Tree (Core.not' bdd)

  let equals a b = Core.equals (to_core a) (to_core b)
  let asserttrue v = of_core (Core.asserttrue v)
  let assertfalse v = of_core (Core.assertfalse v)
  let assertvar v value = if value then asserttrue v else assertfalse v
  let equal_var a b = of_core (Core.equal_var a b)

  (* Remappe une affectation de l'union des supports vers une table d'entrée. *)
  let table_index vars all_vars assignment =
    let rec index vars bit result = match vars with
      | [] -> result
      | v :: rest ->
          let rec find pos = function
            | [] -> assert false
            | x :: xs -> if Var.equal v x then pos else find (pos + 1) xs
          in
          let pos = find 0 all_vars in
          let result = if assignment land (1 lsl pos) <> 0 then result lor bit else result in
          index rest (bit lsl 1) result
    in index vars 1 0

  let (&&&) a b = match a, b with
    | Int64 (_, ta), _ when ta = 0L -> f
    | _, Int64 (_, tb) when tb = 0L -> f
    | Int64 (_, ta), _ when ta = Int64.minus_one -> b
    | _, Int64 (_, tb) when tb = Int64.minus_one -> a
    | Int64 (va, ta), Int64 (vb, tb) when List.length va = List.length vb && List.for_all2 Var.equal va vb ->
        Int64 (va, Int64.logand ta tb)
    | Int64 (va, ta), Int64 (vb, tb) ->
        let vars = VarsSet.elements (VarsSet.union (VarsSet.from_list va) (VarsSet.from_list vb)) in
        if List.length vars > 6 then of_core (Core.( &&& ) (to_core a) (to_core b))
        else begin
          let result = ref 0L in
          for i = 0 to 63 do
            if table_bit ta (table_index va vars i) && table_bit tb (table_index vb vars i) then
              result := Int64.logor !result (Int64.shift_left 1L i)
          done;
          Int64 (vars, !result)
        end
    | _ -> of_core (Core.( &&& ) (to_core a) (to_core b))

  let (|||) a b = not' (not' a &&& not' b)
  let conj = function
    | [] -> assert false
    | hd :: tl -> List.fold_left ( &&& ) hd tl
  let disj = function
    | [] -> assert false
    | hd :: tl -> List.fold_left ( ||| ) hd tl

  let fetch get = function
    | Tree bdd -> Core.fetch get bdd
    | Int64 (vars, table) ->
        let rec index vars bit result = match vars with
          | [] -> result
          | v :: rest ->
              index rest (bit lsl 1) (if get v then result lor bit else result)
        in table_bit table (index vars 1 0)

  let count_exact vars bdd = Core.count_exact vars (to_core bdd)
  let count vars bdd = Core.count vars (to_core bdd)
  let iter fn vars bdd = Core.iter fn vars (to_core bdd)
  let rename_variables map bdd = of_core (Core.rename_variables map (to_core bdd))
  let swap_adjacent map bdd = of_core (Core.swap_adjacent map (to_core bdd))
  let polarity_flip vars bdd = of_core (Core.polarity_flip vars (to_core bdd))
  let remove_variables set bdd = of_core (Core.remove_variables set (to_core bdd))
  let and_exists vars a b =
    if VarsSet.is_empty vars then a &&& b
    else match a,b with
    | Int64 (_, ta), _ when ta = 0L -> f
    | _, Int64 (_, tb) when tb = 0L -> f
    | _ -> of_core (Core.and_exists vars (to_core a) (to_core b))

  let and_exists_flip vars map a b =
    if VarsMap.is_empty map then and_exists vars a b
    else match a,b with
    | Int64 (_, ta), _ when ta = 0L -> f
    | _, Int64 (_, tb) when tb = 0L -> f
    | _ -> of_core (Core.and_exists_flip vars map (to_core a) (to_core b))

end

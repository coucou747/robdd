(* Les indices C sont fournis par Var et restent les mêmes dans tous les
   graphes du foncteur. La table locale permet de retrouver la variable OCaml
   à partir d'un indice, sans reconstruire les opérandes des opérations. *)
module Make (Config : sig val version : int end) (Var : Intf.IndexedVariable)
    : Intf.S with type var = Var.t = struct
  module VarsSet = struct
    include Set.Make(Var)
    let from_list = List.fold_left (fun s v -> add v s) empty
  end
  module VarsMap = struct
    include Map.Make(Var)
    let from_list values = List.fold_left (fun m (k, v) -> add k v m) empty values
  end
  module IntMap = Map.Make(Int)
  type var = Var.t
  type t = { vars : var IntMap.t; root : C_native.t }
  let version = Config.version
  let ctrue = C_native.constant version true
  let cfalse = C_native.constant version false
  let t = { vars = IntMap.empty; root = ctrue }
  let f = { vars = IntMap.empty; root = cfalse }
  let top = C_native.top
  let children = C_native.children
  let truth = C_native.truth

  (* Compare les fonctions même lorsque leurs racines ne sont pas identiques. *)
  let equal_raw a b =
    let cache = Hashtbl.create 128 in
    let rec equal a b =
      if a = b then true else
      let va = top a and vb = top b in
      if va < 0 && vb < 0 then truth a = truth b else
      match Hashtbl.find_opt cache (a, b) with
      | Some result -> result
      | None ->
          let v = max va vb in
          let at, af = if va = v then children a else a, a in
          let bt, bf = if vb = v then children b else b, b in
          let result = equal at bt && equal af bf in
          Hashtbl.add cache (a, b) result; result
    in equal a b

  let node var yes no =
    if yes = no then yes else C_native.node version var yes no

  let rec_with_cache fn =
    let cache = Hashtbl.create 128 in
    let rec loop x =
      match Hashtbl.find_opt cache x with
      | Some result -> result
      | None ->
          let result = fn loop x in
          Hashtbl.add cache x result;
          result
    in loop

  let neg = C_native.not_
  let both = C_native.and_
  let either = C_native.or_
  let not' a = { a with root = neg a.root }
  let index v =
    let i = Var.index v in
    if i < 0 || Int64.compare (Int64.of_int i) 0x7fffffffL > 0 then
      invalid_arg "ROBDD C : indice de variable hors limites";
    i

  let add_var i v vars =
    match IntMap.find_opt i vars with
    | None -> IntMap.add i v vars
    | Some old when Var.equal old v -> vars
    | Some _ -> invalid_arg "ROBDD C : deux variables ont le même indice"

  let validate_order vars =
    ignore (IntMap.fold (fun _ v previous ->
      (match previous with
       | Some previous when Var.compare previous v <= 0 ->
           invalid_arg "ROBDD C : indices incompatibles avec l'ordre des variables"
       | _ -> ());
      Some v) vars None)

  let vars_union a b =
    let vars = IntMap.fold add_var a b in
    validate_order vars;
    vars

  (* Utilisé seulement pour un renommage demandé explicitement. *)
  let reindex indices root =
    let rebuild = rec_with_cache (fun loop a ->
      let v = top a in
      if v < 0 then a else
      let yes, no = children a in
      node (IntMap.find v indices) (loop yes) (loop no)) in
    rebuild root

  let (&&&) a b =
    let vars = vars_union a.vars b.vars in
    { vars; root = both a.root b.root }
  let (|||) a b =
    let vars = vars_union a.vars b.vars in
    { vars; root = either a.root b.root }
  let asserttrue v =
    let i = index v in { vars = IntMap.singleton i v; root = node i ctrue cfalse }
  let assertfalse v =
    let i = index v in { vars = IntMap.singleton i v; root = node i cfalse ctrue }
  let assertvar v value = if value then asserttrue v else assertfalse v
  let equal_var v1 v2 =
    if Var.equal v1 v2 then t else
    (asserttrue v1 &&& asserttrue v2) ||| (assertfalse v1 &&& assertfalse v2)
  let conj = function
    | [] -> assert false
    | [x] -> x
    | xs ->
        let vars = List.fold_left (fun vars b -> vars_union vars b.vars)
            (List.hd xs).vars (List.tl xs) in
        { vars; root = C_native.multi_and version (Array.of_list (List.map (fun b -> b.root) xs)) }
  let disj = function
    | [] -> assert false
    | xs -> not' (conj (List.map not' xs))

  let equals a b =
    ignore (vars_union a.vars b.vars);
    equal_raw a.root b.root

  let fetch get bdd =
    let rec loop a =
      let v = top a in
      if v < 0 then truth a else
      let yes, no = children a in
      loop (if get (IntMap.find v bdd.vars) then yes else no)
    in loop bdd.root

  let rename_variables map bdd =
    let unchanged = IntMap.for_all (fun _ v ->
      match VarsMap.find_opt v map with None -> true | Some v' -> Var.equal v v') bdd.vars in
    if unchanged then bdd else
    if version = 5 || version = 6 then begin
      (* Le C natif renvoie le support réel, pour ne pas reconstruire une
         correspondance OCaml en traversant le graphe par petits appels C. *)
      let mappings = VarsMap.bindings map
        |> List.filter_map (fun (old_var, new_var) ->
            let active_metadata = IntMap.fold (fun _ v active -> active || Var.equal v old_var)
                bdd.vars false in
            if active_metadata then Some (index old_var, index new_var) else None)
        |> List.sort (fun (a, _) (b, _) -> Int.compare a b) in
      let from_indices = Array.of_list (List.map fst mappings) in
      let to_indices = Array.of_list (List.map snd mappings) in
      let root, support = C_native.rename_variables version bdd.root from_indices to_indices in
      let variables = Array.fold_left (fun variables old_index ->
        let old_var = IntMap.find old_index bdd.vars in
        let new_var = match VarsMap.find_opt old_var map with Some v -> v | None -> old_var in
        add_var (index new_var) new_var variables) IntMap.empty support in
      validate_order variables;
      { vars = variables; root }
    end else begin
    (* Les métadonnées peuvent contenir des variables éliminées par une
       opération : seul le support réel participe au renommage. *)
    let seen = Hashtbl.create 128 in
    let variables = ref IntMap.empty and indices = ref IntMap.empty in
    let rec collect a =
      let v = top a in
      if v >= 0 && not (Hashtbl.mem seen a) then begin
        Hashtbl.add seen a ();
        let old = IntMap.find v bdd.vars in
        let renamed = match VarsMap.find_opt old map with Some v -> v | None -> old in
        let i = index renamed in
        variables := add_var i renamed !variables;
        indices := IntMap.add v i !indices;
        let yes, no = children a in collect yes; collect no
      end
    in
    collect bdd.root;
    validate_order !variables;
    (* Vérifie aussi que le renommage conserve l'ordre des variables actives. *)
    let previous = ref None in
    IntMap.iter (fun _ i ->
      (match !previous with
       | Some p when p >= i -> invalid_arg "ROBDD C : renommage non ordonné"
       | _ -> ());
      previous := Some i) !indices;
    let unchanged = IntMap.for_all (fun old_index new_index -> old_index = new_index) !indices in
    { vars = !variables; root = if unchanged then bdd.root else reindex !indices bdd.root }
    end

  let remove_variables set bdd =
    if version = 5 || version = 6 then begin
      let indices = IntMap.fold (fun index var acc ->
        if VarsSet.mem var set then index :: acc else acc) bdd.vars []
        |> List.sort Int.compare |> Array.of_list in
      { bdd with root = C_native.remove_variables version bdd.root indices }
    end else begin
    let transform = rec_with_cache (fun loop a ->
      let v = top a in
      if v < 0 then a else
      let yes, no = children a in
      let yes = loop yes and no = loop no in
      if VarsSet.mem (IntMap.find v bdd.vars) set then either yes no else node v yes no) in
    { bdd with root = transform bdd.root }
    end

  let count vars bdd =
    let sorted = List.sort Var.compare vars in
    let indices = Array.of_list (List.map index sorted) in
    for i = 1 to Array.length indices - 1 do
      if indices.(i - 1) <= indices.(i) then
        invalid_arg "count : variables répétées ou indices incompatibles"
    done;
    C_native.count indices bdd.root

  let iter fn vars bdd =
    let vars = Array.of_list (List.sort Var.compare vars) in
    let rec loop i acc a =
      let v = top a in
      if v < 0 && not (truth a) then ()
      else if i = Array.length vars then
        if v < 0 then fn acc else invalid_arg "iter : variable manquante"
      else if v < 0 || Var.compare vars.(i) (IntMap.find v bdd.vars) < 0 then begin
        loop (i + 1) ((vars.(i), true) :: acc) a;
        loop (i + 1) ((vars.(i), false) :: acc) a
      end else if Var.compare vars.(i) (IntMap.find v bdd.vars) = 0 then begin
        let yes, no = children a in
        loop (i + 1) ((vars.(i), true) :: acc) yes;
        loop (i + 1) ((vars.(i), false) :: acc) no
      end else invalid_arg "iter : variable manquante"
    in loop 0 [] bdd.root

  let count_nodes bdd =
    let seen = Hashtbl.create 128 in
    let rec loop a =
      if top a < 0 || Hashtbl.mem seen a then 0 else begin
        Hashtbl.add seen a ();
        let yes, no = children a in 1 + loop yes + loop no
      end
    in loop bdd.root

  let pp formatter bdd =
    let ids = Hashtbl.create 128 in
    let rec emit a =
      match Hashtbl.find_opt ids a with
      | Some id -> id
      | None ->
          let id = Hashtbl.length ids in
          Hashtbl.add ids a id;
          let v = top a in
          if v < 0 then Format.fprintf formatter "%d [label=\"%b\"];@\n" id (truth a)
          else begin
            Format.fprintf formatter "%d [label=\"%a\"];@\n" id Var.pp (IntMap.find v bdd.vars);
            let yes, no = children a in
            let yi = emit yes and ni = emit no in
            Format.fprintf formatter "%d -> %d [arrowhead=box];@\n%d -> %d [arrowhead=obox];@\n" id yi id ni
          end;
          id
    in ignore (emit bdd.root)
end

(* Les indices C sont fournis par Var et restent les mêmes dans tous les
   graphes du foncteur. La table locale permet de retrouver la variable OCaml
   à partir d'un indice, sans reconstruire les opérandes des opérations. *)
module Make (Config : sig val version : int end) (Var : Intf.IndexedVariable)
    : sig
      include Intf.S with type var = Var.t
      val restrict_constants : (var * bool) list -> t -> t
      val intersects : t -> t -> bool
      val and_exists_bounded : work:int -> VarsSet.t -> t -> t -> t option
      val count_exact_with_nodes : var list -> t -> string * int
    end = struct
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

  module Node_count = Count_nodes.Make(struct
    type t=C_native.t
    type key=nativeint
    let key root =
      let id=C_native.node_id root in
      if id=Nativeint.zero then None else Some id
    let children=C_native.children
  end)
  let count_nodes bdd =
    if version=7 then C_native.count_nodes bdd.root else Node_count.count_nodes bdd.root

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
  let intersects a b =
    ignore(vars_union a.vars b.vars);
    if version=7 then C_native.intersects a.root b.root
    else not(C_native.equal (both a.root b.root) cfalse)

  let restrict_constants bindings =
    let bindings=VarsMap.bindings(VarsMap.from_list bindings)
      |> List.map(fun(v,b)->index v,b)
      |> List.sort(fun(a,_) (b,_)->Int.compare a b) in
    if bindings=[] then Fun.id else begin
      if version<>7 then invalid_arg "restrict_constants: C68MT required";
      let vars=Array.of_list(List.map fst bindings) in
      let values=Array.of_list(List.map(fun(_,b)->Bool.to_int b)bindings) in
      fun bdd -> {bdd with root=C_native.restrict_constants bdd.root vars values}
    end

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
        let vars = List.fold_left (fun vars b -> IntMap.fold add_var b.vars vars)
            IntMap.empty xs in
        validate_order vars;
        { vars; root = C_native.multi_and version (Array.of_list (List.map (fun b -> b.root) xs)) }
  let disj = function
    | [] -> assert false
    | xs -> not' (conj (List.map not' xs))

  (* Var.index est injectif et cohérent avec l'ordre, selon IndexedVariable. *)
  let equals a b = C_native.equal a.root b.root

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
    if version = 5 || version = 6 || version = 7 then begin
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

  let swap_adjacent map bdd =
    VarsMap.iter (fun v w ->
      match VarsMap.find_opt w map with
      | Some back when Var.equal back v && (version<>7 || index w = (index v lxor 1)) -> ()
      | _ -> invalid_arg "swap_adjacent : correspondance non réciproque ou indices invalides") map;
    (* Metadata can contain eliminated variables. Only inspect the physical
       support if the supplied map omits one of those metadata entries. The
       native permutation itself never performs a support prepass. *)
    if not (IntMap.for_all (fun _ v -> VarsMap.mem v map) bdd.vars) then begin
      let seen=Hashtbl.create 128 in
      let rec check root =
        let i=top root in
        if i>=0 && not (Hashtbl.mem seen root) then begin
          Hashtbl.add seen root ();
          if not (VarsMap.mem (IntMap.find i bdd.vars) map) then
            invalid_arg "swap_adjacent : variable sans correspondance";
          let yes,no=children root in check yes; check no
        end in
      check bdd.root
    end;
    let variables = IntMap.fold (fun _ v acc ->
      match VarsMap.find_opt v map with None -> acc
      | Some w -> add_var (index w) w acc) bdd.vars IntMap.empty in
    validate_order variables;
    let root = if version=7 then C_native.swap_adjacent bdd.root else
      let rebuild=rec_with_cache (fun loop a ->
        let v=top a in
        if v<0 then a else
        let yes,no=children a in
        let w=VarsMap.find (IntMap.find v bdd.vars) map in
        let selector=node (index w) ctrue cfalse in
        either (both selector (loop yes)) (both (neg selector) (loop no))) in
      rebuild bdd.root in
    {vars=variables;root}

  let polarity_flip vars bdd =
    let selected = VarsSet.from_list vars in
    if VarsSet.is_empty selected then bdd else
    if version = 5 || version = 6 || version = 7 then begin
      let indices = VarsSet.elements selected |> List.map index
        |> List.sort_uniq Int.compare |> Array.of_list in
      { bdd with root = C_native.polarity_flip version bdd.root indices }
    end else begin
      let flip = rec_with_cache (fun loop a ->
        let v = top a in
        if v < 0 then a else
        let yes, no = children a in
        let yes = loop yes and no = loop no in
        if VarsSet.mem (IntMap.find v bdd.vars) selected then node v no yes
        else node v yes no) in
      { bdd with root = flip bdd.root }
    end

  let remove_variables set bdd =
    if version = 5 || version = 6 || version = 7 then begin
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

  let and_exists set a b =
    if version = 5 || version = 6 || version = 7 then begin
      let vars = vars_union a.vars b.vars in
      (* Keep the complete set stable across operands with different supports. *)
      let indices = VarsSet.elements set |> List.map index
        |> List.sort_uniq Int.compare |> Array.of_list in
      { vars; root = C_native.and_exists version a.root b.root indices }
    end else remove_variables set (a &&& b)

  let and_exists_flip set map a b =
    if VarsMap.is_empty map then and_exists set a b
    else if version=7 && VarsMap.for_all (fun from into ->
      let source=index from in
      source<=65535 && index into = (source lxor 1) && VarsSet.mem into set) map then begin
      (* Each destination is eliminated before renaming. Adjacent moves
         therefore preserve order and cannot merge surviving variables. *)
      let indices=VarsSet.elements set |> List.map index |> List.filter (fun i -> i<=65535)
        |> List.sort Int.compare |> Array.of_list in
      let moves=VarsMap.bindings map |> List.map (fun (from,_) -> index from) |> Array.of_list in
      let vars=vars_union a.vars b.vars in
      let vars=VarsSet.fold (fun v vars -> IntMap.remove (index v) vars) set vars in
      let vars=VarsMap.fold (fun from into vars ->
        let source=index from in
        if IntMap.mem source vars then add_var (index into) into (IntMap.remove source vars)
        else vars) map vars in
      {vars;root=C_native.and_exists_flip a.root b.root indices moves}
    end else rename_variables map (and_exists set a b)

  let and_exists_bounded ~work set a b =
    let indices = VarsSet.elements set |> List.map index
      |> List.sort_uniq Int.compare |> Array.of_list in
    C_native.and_exists_bounded a.root b.root indices work
    |> Option.map (fun root -> {vars = vars_union a.vars b.vars; root})

  let count vars bdd =
    let sorted = List.sort Var.compare vars in
    let indices = Array.of_list (List.map index sorted) in
    for i = 1 to Array.length indices - 1 do
      if indices.(i - 1) <= indices.(i) then
        invalid_arg "count : variables répétées ou indices incompatibles"
    done;
    C_native.count indices bdd.root

  let count_exact_generic vars bdd =
    let sorted=List.sort Var.compare vars in
    let indices=List.map index sorted in
    let rec check = function a::(b::_ as rest) ->
      if a<=b then invalid_arg "count_exact: duplicate or incompatible variables";
      check rest | _ -> () in
    check indices;
    let module Exact=Count_exact.Make(Var)(struct
      type t=C_native.t
      (* Native custom comparison/hash includes complement and compact leaves. *)
      type key=C_native.t
      let key n=n
      let view n=let v=top n in
        if v<0 then `Terminal(truth n)
        else let y,no=children n in `Node(IntMap.find v bdd.vars,y,no)
    end) in
    Exact.count vars bdd.root

  let count_exact_with_nodes vars bdd =
    let sorted=List.sort Var.compare vars in
    let indices=Array.of_list(List.map index sorted) in
    for i=1 to Array.length indices-1 do
      if indices.(i-1)<=indices.(i) then invalid_arg "count_exact: duplicate or incompatible variables"
    done;
    if version=7 && Array.length indices<=256 && Array.for_all(fun i->i<256)indices
    then C_native.count_exact indices bdd.root
    else count_exact_generic vars bdd,count_nodes bdd

  let count_exact vars bdd =
    if version=7 then fst(count_exact_with_nodes vars bdd)
    else count_exact_generic vars bdd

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

end

(* Les indices C sont fournis par Var et restent les mêmes dans tous les
   graphes du foncteur. La table locale permet de retrouver la variable OCaml
   à partir d'un indice, sans reconstruire les opérandes des opérations. *)
module Make (Config : sig val version : int end) (Var : Intf.IndexedVariable)
    : sig
      include Intf.S with type var = Var.t
      val restrict_constants : (var * bool) list -> t -> t
      val intersects : t -> t -> bool
      val and_exists_many_bounded : work:int -> VarsSet.t -> t -> t array -> t array
      val and_exists_many : VarsSet.t -> t -> t array -> t array
      val and_exists_assign : native:bool -> check:(unit -> unit) -> VarsSet.t -> t -> t -> t -> t
      val and_exists_assign_except : native:bool -> check:(unit -> unit) -> VarsSet.t -> t -> t -> t -> t -> t
      val and_exists_flip_bounded : work:int -> VarsSet.t -> var VarsMap.t -> t -> t -> t option
      val and_exists_bounded : work:int -> VarsSet.t -> t -> t -> t option
      val close_below : check:(unit -> unit) -> level:int ->
        close:(check:(unit -> unit) -> t -> t) -> t -> (t * int * int) option
      val rename_with_zeros_many : check:(unit -> unit) -> ?on_root:(int -> t -> unit) ->
        mapping:(var * var) list -> zeros:var list -> t list -> t list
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

  let rename_with_zeros_many ~check ?(on_root=fun _ _->()) ~mapping ~zeros roots =
    let target_vars=ref IntMap.empty in
    let bound v=let i=index v in
      if version=7 && i>65535 then invalid_arg "C68MT widening index";i in
    let zero_map=List.fold_left(fun m v->check();add_var (bound v) v m)IntMap.empty zeros in
    let zeros=IntMap.bindings zero_map |> Array.of_list in
    let mapping=List.map(fun(a,b)->index a,bound b,b)mapping
      |> List.sort(fun(a,_,_)(b,_,_)->Int.compare a b) in
    let targets=Hashtbl.create 32 in
    let previous_source=ref (-1) and previous_target=ref (-1) and rank=ref 0 in
    List.iter(fun(source,target,v)->
      check();
      if source<= !previous_source || target<= !previous_target || IntMap.mem target zero_map then
        invalid_arg "C68MT invalid widening order or zero overlap";
      while !rank<Array.length zeros && fst zeros.(!rank)<target do incr rank done;
      Hashtbl.add targets source (target,!rank);
      target_vars:=add_var target v !target_vars;
      previous_source:=source;previous_target:=target)mapping;
    target_vars:=IntMap.fold add_var zero_map !target_vars;
    validate_order !target_vars;
    let memo=Hashtbl.create 128 in
    let rec visit tasks values = match tasks with
      | []->(match values with [root]->root | _->assert false)
      | `Visit(limit,root)::rest->
        check();
        if C_native.equal root cfalse then visit rest (root::values) else
        (match Hashtbl.find_opt memo (root,limit) with
         | Some result->visit rest (result::values)
         | None->
           let source=top root in
           let target,below=if source<0 then -1,0 else
             match Hashtbl.find_opt targets source with
             | Some pair->pair | None->invalid_arg "C68MT missing widening variable" in
           if limit<below then invalid_arg "C68MT invalid widening suffix";
           if limit>below then
             visit (`Visit(limit-1,root)::`Zero(root,limit,fst zeros.(limit-1))::rest) values
           else if source<0 then begin
             Hashtbl.add memo (root,limit) root;visit rest (root::values)
           end else begin
             let yes,no=children root in
             visit (`Visit(below,yes)::`Visit(below,no)::`Finish(root,limit,target)::rest) values
           end)
      | `Zero(original,limit,variable)::rest->
        check();
        (match values with
         | low::values->let result=node variable cfalse low in
           Hashtbl.replace memo (original,limit) result;visit rest(result::values)
         | _->assert false)
      | `Finish(original,limit,variable)::rest->
        check();
        (match values with
         | no::yes::values->let result=node variable yes no in
           Hashtbl.replace memo (original,limit) result;visit rest(result::values)
         | _->assert false)
    in
    List.mapi(fun i bdd->
      check();
      let root=visit [`Visit(Array.length zeros,bdd.root)] [] in
      let result={vars= !target_vars;root} in
      on_root i result;check();result)roots

  let close_below ~check ~level ~close bdd =
    let level=max 5 level in
    let memo=Hashtbl.create 128 in
    let metadata=ref bdd.vars and calls=ref 0 and hits=ref 0 in
    let exception Abandon in
    let remember key value =
      if Hashtbl.length memo>=500000 then raise Abandon;
      Hashtbl.replace memo key value
    in
    let rec visit tasks values = match tasks with
      | [] -> (match values with [root]->root | _->assert false)
      | `Visit root :: rest ->
        check();
        if C_native.equal root cfalse then visit rest (root::values) else
        (match Hashtbl.find_opt memo root with
         | Some result->incr hits;visit rest (result::values)
         | None->
           if Hashtbl.length memo>=500000 then raise Abandon;
           let variable=top root in
           if variable>level then begin
             let yes,no=children root in
             visit (`Visit yes :: `Visit no :: `Finish(root,variable) :: rest) values
           end else begin
             incr calls;
             let result=close ~check {vars=bdd.vars;root} in
             check();
             if top result.root>level then raise Abandon;
             if result.vars != !metadata then metadata:=vars_union !metadata result.vars;
             remember root result.root;
             visit rest (result.root::values)
           end)
      | `Finish(original,variable)::rest ->
        check();
        (match values with
         | no::yes::values->
           let result=node variable yes no in
           remember original result;visit rest (result::values)
         | _->assert false)
    in
    try
      let root=visit [`Visit bdd.root] [] in
      Some({vars= !metadata;root}, !calls, !hits)
    with Abandon->None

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

  (* Read source operands and the exclusion set in their respective frames.
     Assigned axes are projected in the source frame, then reinstalled in
     the target frame. Explicit continuations also handle 65,536-axis cubes. *)
  let assigned_projection ~check set a b assigned known =
    let selected=VarsSet.fold(fun v axes->IntMap.add (index v) () axes)set IntMap.empty in
    let rec cube root fixed =
      check();
      if C_native.equal root ctrue then Some fixed else
      if C_native.equal root cfalse then None else
      let variable=top root in
      if not(IntMap.mem variable selected) then None else
      let high,low=children root in
      if C_native.equal low cfalse then cube high ((variable,true)::fixed)
      else if C_native.equal high cfalse then cube low ((variable,false)::fixed)
      else None in
    let fallback ()=check();let result=assigned &&& and_exists set a b &&& not' known in check();result in
    if C_native.equal assigned.root cfalse || C_native.equal known.root ctrue then f else
    match cube assigned.root [] with
    | None->fallback()
    | Some fixed when not(C_native.equal known.root cfalse) && List.length fixed<>IntMap.cardinal selected->fallback()
    | Some fixed->
      let vars=vars_union (vars_union a.vars b.vars) (vars_union assigned.vars known.vars) in
      let high_fixed=Array.of_list(List.filter(fun(i,_)->i>=6)fixed) in
      let low_cube=List.fold_left(fun root (i,value)->
        if i>=6 then root else if value then node i root cfalse else node i cfalse root)ctrue fixed in
      let low_selected=IntMap.bindings selected |> List.filter_map(fun(i,())->if i<6 then Some i else None) |> Array.of_list in
      let first_selected=match IntMap.min_binding_opt selected with None->max_int | Some(i,())->i in
      let memo=Hashtbl.create 128 in
      let at level root=if top root=level then children root else root,root in
      let rec visit tasks values =match tasks with
        | []->(match values with [root]->root | _->assert false)
        | `Visit(remaining,a,b,known)::rest->
          check();
          let key=remaining,a,b,known in
          if C_native.equal a cfalse || C_native.equal b cfalse || C_native.equal known ctrue then visit rest(cfalse::values) else
          (match Hashtbl.find_opt memo key with
           | Some result->visit rest(result::values)
           | None->
             let highest=max (top known) (max(top a)(top b)) in
             if remaining>0 && fst high_fixed.(remaining-1)>highest then
               let i,value=high_fixed.(remaining-1) in
               visit (`Visit(remaining-1,a,b,known)::`Wrap(key,i,value)::rest) values
             else if highest<=5 then begin
               let projected=C_native.and_exists version a b low_selected in
               let result=both low_cube (both projected (neg known)) in
               Hashtbl.add memo key result;visit rest(result::values)
             end else if remaining=0 && highest<first_selected then begin
               let result=both (both a b) (neg known) in
               Hashtbl.add memo key result;visit rest(result::values)
             end else begin
               let ah,al=at highest a and bh,bl=at highest b and kh,kl=at highest known in
               let fixed=if remaining>0 && fst high_fixed.(remaining-1)=highest then Some(snd high_fixed.(remaining-1)) else None in
               let next=if Option.is_some fixed then remaining-1 else remaining in
               let quantified=IntMap.mem highest selected in
               let kh,kl=match fixed with
                 | Some value->let target=if value then kh else kl in target,target
                 | None->kh,kl in
               visit (`Visit(next,ah,bh,kh)::`Visit(next,al,bl,kl)::`Finish(key,highest,quantified,fixed)::rest) values
             end)
        | `Wrap(key,i,value)::rest->
          check();
          (match values with root::values->
             let result=if value then node i root cfalse else node i cfalse root in
             Hashtbl.replace memo key result;visit rest(result::values)
           | _->assert false)
        | `Finish(key,i,quantified,fixed)::rest->
          check();
          (match values with low::high::values->
             let result=if quantified then either high low else node i high low in
             let result=match fixed with
               | None->result
               | Some true->node i result cfalse
               | Some false->node i cfalse result in
             Hashtbl.replace memo key result;visit rest(result::values)
           | _->assert false)
      in
      {vars;root=visit [`Visit(Array.length high_fixed,a.root,b.root,known.root)] []}

  let project_assign ~native ~check set a b assigned known =
    if version<>7 || not native then assigned_projection ~check set a b assigned known
    else begin
      check();
      let indices=VarsSet.elements set |> List.map index
        |> List.sort_uniq Int.compare |> Array.of_list in
      let vars=vars_union (vars_union a.vars b.vars) (vars_union assigned.vars known.vars) in
      let fallback ()=assigned &&& and_exists set a b &&& not' known in
      let projected=
        try C_native.project_assign a.root b.root assigned.root known.root indices
        with Out_of_memory->check();C_native.c68mt_collect();None in
      let result=match projected with Some root->{vars;root}|None->fallback() in
      check();result
    end
  let and_exists_assign ~native ~check set a b assigned = project_assign ~native ~check set a b assigned f
  let and_exists_assign_except ~native ~check set a b assigned known = project_assign ~native ~check set a b assigned known

  let and_exists_many set root sources =
    if version<>7 then Array.map(and_exists set root)sources else
    let metadata=Array.map(fun source->vars_union root.vars source.vars)sources in
    let indices=VarsSet.elements set |> List.map index
      |> List.sort_uniq Int.compare |> Array.of_list in
    let values=C_native.and_exists_many root.root (Array.map(fun b->b.root)sources)indices in
    Array.mapi(fun i root->{vars=metadata.(i);root})values

  let and_exists_many_bounded ~work set root sources =
    let indices=VarsSet.elements set |> List.map index
      |> List.sort_uniq Int.compare |> Array.of_list in
    let values=C_native.and_exists_many_bounded root.root (Array.map(fun b->b.root)sources)indices work in
    Array.mapi(fun i value->{vars=vars_union root.vars sources.(i).vars;root=value})values

  let adjacent_projection set map =
    version=7 && VarsMap.for_all (fun from into ->
      let source=index from in
      source<=65535 && index into = (source lxor 1) && VarsSet.mem into set) map

  let flip_arguments set map a b =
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
      vars,indices,moves

  let project_rename ~work set map a b =
    let indices=VarsSet.elements set |> List.map index
      |> List.sort_uniq Int.compare |> Array.of_list in
    let mappings=VarsMap.bindings map |> List.map(fun(from,into)->index from,index into)
      |> List.sort (fun (a,_) (b,_)->Int.compare a b) in
    let from=Array.of_list(List.map fst mappings) and into=Array.of_list(List.map snd mappings) in
    let vars=vars_union a.vars b.vars |> IntMap.filter(fun _ v->not(VarsSet.mem v set)) in
    (* A conservative metadata collision may correspond to an absent axis.
       Let the original rename path validate these ambiguous mappings. *)
    let metadata =
      try Some(IntMap.fold(fun _ v acc->
        let v=Option.value ~default:v (VarsMap.find_opt v map) in
        if IntMap.mem (index v) acc then raise Exit;
        add_var (index v) v acc)vars IntMap.empty)
      with Exit->None in
    match metadata with
    | None->None
    | Some vars->C_native.project_rename a.root b.root indices (from,into) work
      |> Option.map(Option.map(fun root->{vars;root}))

  let and_exists_flip set map a b =
    if VarsMap.is_empty map then and_exists set a b
    else if adjacent_projection set map then
      let vars,indices,moves=flip_arguments set map a b in
      {vars;root=C_native.and_exists_flip a.root b.root indices moves}
    else if version=7 then
      (match project_rename ~work:0 set map a b with
       | Some(Some root)->root
       | _->rename_variables map (and_exists set a b))
    else rename_variables map (and_exists set a b)

  let and_exists_bounded ~work set a b =
    let indices = VarsSet.elements set |> List.map index
      |> List.sort_uniq Int.compare |> Array.of_list in
    C_native.and_exists_bounded a.root b.root indices work
    |> Option.map (fun root -> {vars = vars_union a.vars b.vars; root})

  let and_exists_flip_bounded ~work set map a b =
    if VarsMap.is_empty map then and_exists_bounded ~work set a b
    else if adjacent_projection set map then
      let vars,indices,moves=flip_arguments set map a b in
      C_native.and_exists_flip_bounded a.root b.root indices moves work
      |> Option.map(fun root->{vars;root})
    else if version=7 && work>0 then
      (match project_rename ~work set map a b with
       | Some result->result
       | None->Option.map (rename_variables map) (and_exists_bounded ~work set a b))
    else Option.map (rename_variables map) (and_exists_bounded ~work set a b)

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

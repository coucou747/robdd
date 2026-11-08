open Util

module Make (Var : Intf.Variable) : Intf.S with type var = Var.t = struct

  module VarsSet = struct
    include Set.Make(Var)
    let from_list li = List.fold_left (fun acc key -> add key acc) empty li
  end
  module VarsMap = struct
    include Map.Make(Var)
    let from_list li = List.fold_left (fun acc (key, v) -> add key v acc) empty li
  end

  type t0 = True | False | Tree of Var.t * t * t
  and t = { id : int; t : t0 }

  let equals a b = a.id = b.id

  type alias = t

  type var = Var.t

  let rec fetch get x = match x.t with
  | True -> true
  | False -> false
  | Tree (var, iftrue, iffalse) ->
      if get var then fetch get iftrue else fetch get iffalse

  let dessus v t = match t.t with
  | Tree(v2, _, _) -> begin match Var.compare v v2 with
    | c when c < 0 -> true
    | _ -> Format.fprintf Format.err_formatter "Erreur : %a < %a@\n%!" Var.pp v Var.pp v2; false
  end
  | _ -> true

  module W = Weak.Make(struct
    type t = alias
          
    let hash t = match t.t with
    | True -> 0
    | False -> 1
    | Tree (var, iftrue, iffalse) -> Hashtbl.hash (var, iftrue.id, iffalse.id)

    let equal t0 t1 = match t0.t, t1.t with
    | True, True -> true
    | False, False -> true
    | Tree (v1, iftrue1, iffalse1), Tree (v2, iftrue2, iffalse2) ->
        iftrue1.id = iftrue2.id && iffalse1.id == iffalse2.id && Var.equal v1 v2
    | _ -> false
  end)

  let cache = W.create hashtbl_size
      
  let link var iftrue iffalse =
    assert (dessus var iftrue);
    assert (dessus var iffalse);
    if iftrue.id = iffalse.id then iftrue else
    let bdd = {id=0; t=Tree (var, iftrue, iffalse) } in
    try W.find cache bdd
    with Not_found ->
      let id = next () in let bdd = {bdd with id=id} in
      begin
        W.add cache bdd;
        bdd
      end
        
  let t = { id = -1; t = True }
  let f = { id = -2; t = False }

  let not' l =
    let cache = Hashtbl.create hashtbl_size in
    let rec func l =
      try Hashtbl.find cache l.id
      with Not_found ->
        match l.t with
        | True -> f
        | False -> t
        | Tree (v, iftrue, iffalse) ->
            let o = link v (func iftrue) (func iffalse)
            in begin
              Hashtbl.add cache l.id o;
              o
            end
    in func l

  let asserttrue v = link v t f
  let assertfalse v = link v f t

  let assertvar v = function true -> asserttrue v | false -> assertfalse v

  let equal_var v1 v2 =
    match Var.compare v1 v2 with
    | 0 -> t
    | c when c < 0 -> link v1 (asserttrue v2) (assertfalse v2)
    | _ -> link v2 (asserttrue v1) (assertfalse v1)

  let rec compare a b = match a.t, b.t with
  | True, True -> 0
  | True, _ -> -1
  | _, True -> 1
  | False, False -> 0
  | False, _ -> -1
  | _, False -> 1
  | Tree (v1, iftrue1, iffalse1), Tree (v2, iftrue2, iffalse2) ->
      match Var.compare v1 v2 with
      | 0 ->
          let o1 = compare iftrue1 iftrue2 in
          if o1 = 0 then compare iffalse1 iffalse2
          else o1
      | x -> x

  let sort li = List.sort compare li

  let op cache iftrue iffalse a b =
    let rec f a b = match a.t, b.t with
    | True, _ -> iftrue b
    | _, True -> iftrue a
    | False, _ -> iffalse b
    | _, False -> iffalse a
    | Tree (v1, iftrue1, iffalse1), Tree(v2, iftrue2, iffalse2) ->
        let key = (a.id, b.id) in
        try Hashtbl.find cache key
        with Not_found ->
          let o = match Var.compare v1 v2 with
          | 0 -> link v1 (f iftrue1 iftrue2) (f iffalse1 iffalse2)
          | c when c < 0 -> link v1 (f iftrue1 b) (f iffalse1 b)
          | _ -> link v2 (f iftrue2 a) (f iffalse2 a)
          in begin
            Hashtbl.add cache key o;
            o
          end
    in f a b

  let andc cache a b = op cache (fun x -> x) (fun _ -> f) a b
  let (&&&) a b = let cache = Hashtbl.create hashtbl_size in andc cache a b

  let orc cache a b = op cache (fun _ -> t) (fun x -> x) a b
  let (|||) a b = let cache = Hashtbl.create hashtbl_size in orc cache a b

  let conj li = (* &&& *)
    let cache = Hashtbl.create hashtbl_size in
    match sort li with
    | [] -> assert false
    | hd::tl -> List.fold_left (andc cache) hd tl

  let disj li = (* || *)
    let cache = Hashtbl.create hashtbl_size in
    match sort li with
    | [] -> assert false
    | hd::tl -> List.fold_left (orc cache) hd tl
 
  let pres_lien f t = match t.t with
    | True -> Format.fprintf f "True"
    | False -> Format.fprintf f "False"
    | Tree (var, _, _) -> Var.pp f var

  let pp_lien f t = Format.fprintf f "%d" t.id

  let rec pp_vars cache f t =
    if not(Hashtbl.mem cache t.id ) then
      begin
        Hashtbl.add cache t.id ();
        match t.t with
        | Tree (_, iftrue, iffalse) ->
            Format.fprintf f "%a [label=\"%a\"];@\n%a%a" pp_lien t pres_lien t
              (pp_vars cache) iftrue
                  (pp_vars cache) iffalse
        | _ -> Format.fprintf f "%a [label=\"%a\"];@\n" pp_lien t pres_lien t
      end
        
  let rec pp_links cache f t =
    if not(Hashtbl.mem cache t.id ) then
      begin
        Hashtbl.add cache t.id ();
        match t.t with
        | Tree (_, iftrue, iffalse) ->
            Format.fprintf f "%a -> %a [arrowhead=box];@\n%a -> %a [arrowhead=obox];@\n%a%a"
              pp_lien t pp_lien iftrue
                  pp_lien t pp_lien iffalse
                      (pp_links cache) iftrue
                          (pp_links cache) iffalse
        | _ -> ()
      end

  let pp f t =
    let cachevars = Hashtbl.create hashtbl_size in
    let cachelinks = Hashtbl.create hashtbl_size in
    Format.fprintf f "%a%a" (pp_vars cachevars) t (pp_links cachelinks) t

  let rename_variables map l =
    let cache = Hashtbl.create hashtbl_size in
    let rec transform l = match l.t with
    | True -> t
    | False -> f
    | Tree(v, iftrue, iffalse) ->
        try Hashtbl.find cache l.id
        with Not_found ->
          let iftrue = transform iftrue
          and iffalse = transform iffalse in
          let o =
            let v' = try VarsMap.find v map
            with Not_found -> v in
            link v' iftrue iffalse
          in begin
            Hashtbl.add cache l.id o;
            o
          end
    in transform l

  let remove_variables set l =
    let cache = Hashtbl.create hashtbl_size in
    let rec transform l = match l.t with
    | True -> t
    | False -> f
    | Tree(v, iftrue, iffalse) ->
        try Hashtbl.find cache l.id
        with Not_found ->
          let iftrue = transform iftrue
          and iffalse = transform iffalse in
          let o =
            if VarsSet.mem v set then iftrue ||| iffalse
            else
              link v iftrue iffalse
          in begin
            Hashtbl.add cache l.id o;
            o
          end
    in transform l

  let count_nodes t =
    let cache = Hashtbl.create hashtbl_size in
    let rec transform t = match t.t with
    | True | False -> 0
    | Tree(_, iftrue, iffalse) ->
        if Hashtbl.mem cache t.id
        then 0
        else begin
          Hashtbl.add cache t.id 0;
          1 + transform iftrue + transform iffalse
        end
    in transform t

  let count vars t =
    let cache = Hashtbl.create hashtbl_size in
    let vars = List.sort Var.compare vars in
    let rec count vars t = match vars, t.t with
    | li, True -> 2 ** (List.length li)
    | _, False -> 0
    | [], Tree(_,_,_) -> assert false
    | hd::tl, Tree(v, iftrue, iffalse) ->
        if Var.compare hd v = 0 then
        try Hashtbl.find cache t.id
        with Not_found ->
          let c = count tl iftrue + count tl iffalse
          in begin
            Hashtbl.add cache t.id c;
            c
          end
        else 2 * count tl t
    in count vars t

  let iter f vars t =
    let vars = List.sort Var.compare vars in
    let rec iter acc vars t = match vars, t.t with
    | [], True -> f acc
    | hd::tl, True ->
        iter ((hd, true)::acc) tl t;
        iter ((hd, false)::acc) tl t
    | _, False -> ()
    | [], Tree(_,_,_) -> assert false
    | hd::tl, Tree(v, iftrue, iffalse) ->
        if Var.compare hd v = 0 then
         begin
           iter ((hd, true)::acc) tl iftrue;
           iter ((hd, false)::acc) tl iffalse;
         end
        else
          begin iter ((hd, true)::acc) tl t;
            iter ((hd, false)::acc) tl t
          end
    in iter [] vars t
end

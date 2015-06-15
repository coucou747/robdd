
let rec (--) a b = if a > b then [] else a :: ((a+1) -- b)
let rec ( ** ) a b =
  if b = 0 then 1
  else if b mod 2 = 0 then
    let o = a ** (b / 2) in o * o
  else a * (a ** (b - 1))

(* https://fgiesen.wordpress.com/2009/12/13/decoding-morton-codes/ *)
let part1_by_1 x =
  let x = x land 0x0000ffff in
  let x = (x lxor (x lsl  8)) land 0x00ff00ff in
  let x = (x lxor (x lsl  4)) land 0x0f0f0f0f in
  let x = (x lxor (x lsl  2)) land 0x33333333 in
  let x = (x lxor (x lsl  1)) land 0x55555555 in
  x

let morton x y = (part1_by_1 x) lor (part1_by_1 y lsl 1)

let hashtbl_size = 512

let next =
  let r = ref 0 in
  fun () -> begin
    r := !r + 1;
    !r
  end

module type RobddVar = sig
  type t
  val compare : t -> t -> int
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module type RobddT = sig
  type t
  type var
  val not' : t -> t
  val t : t
  val f : t
  val asserttrue : var -> t
  val assertfalse : var -> t
  val assertvar : var -> bool -> t
  val conj : t list -> t
  val disj : t list -> t
  val (&&&) : t -> t -> t
  val (|||) : t -> t -> t
  val equal_var : var -> var -> t
  val equals : t -> t -> bool
  val fetch : (var -> bool) -> t -> bool
  val pp : Format.formatter -> t -> unit
  val count : var list -> t -> int
  val iter : ((var * bool) list -> unit) -> var list -> t -> unit
  module VarsSet : sig
    include Set.S with type elt = var
    val from_list : var list -> t
  end
  module VarsMap : sig
    include Map.S with type key = var
    val from_list : (var * 'a) list -> 'a t
  end
  val rename_variables : var VarsMap.t -> t -> t
  val remove_variables : VarsSet.t -> t -> t
  val count_nodes : t -> int
end

module Robdd (Var:RobddVar) : RobddT with type var = Var.t = struct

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
    | -1 -> true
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
    | -1 -> link v1 (asserttrue v2) (assertfalse v2)
    | 1 -> link v2 (asserttrue v1) (assertfalse v1)
    | _ -> assert false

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

  let rec op iftrue iffalse a b =
    let cache = Hashtbl.create hashtbl_size in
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
          | -1 -> link v1 (f iftrue1 b) (f iffalse1 b)
          | 1 -> link v2 (f iftrue2 a) (f iffalse2 a)
          | _ -> assert false
          in begin
            Hashtbl.add cache key o;
            o
          end
    in f a b

  let (&&&) a b = op (fun x -> x) (fun _ -> f) a b

  let (|||) a b = op (fun _ -> t) (fun x -> x) a b

  let conj li = (* &&& *)
    match sort li with
    | [] -> assert false
    | hd::tl -> List.fold_left (&&&) hd tl

  let disj li = (* || *)
    match sort li with
    | [] -> assert false
    | hd::tl -> List.fold_left (|||) hd tl
 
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

  let rec pp_small n f t =
    match t.t with
    | True -> Format.fprintf f "True"
    | False -> Format.fprintf f "False"
    | Tree(v, iftrue, iffalse) ->
        if n = 0 then 
          Format.fprintf f "Tree(%a, ..., ...)" Var.pp v
        else
          let p = pp_small (n - 1) in
          Format.fprintf f "Tree(%a, %a, %a)" Var.pp v p iftrue p iffalse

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
    | Tree(v, iftrue, iffalse) ->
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

module RobddNot (Var:RobddVar) : RobddT with type var = Var.t = struct

  module VarsSet = struct
    include Set.Make(Var)
    let from_list li = List.fold_left (fun acc key -> add key acc) empty li
  end
  module VarsMap = struct
    include Map.Make(Var)
    let from_list li = List.fold_left (fun acc (key, v) -> add key v acc) empty li
  end

  type var = Var.t

  type t0 = True | Tree of int * Var.t * t0 * t0 | TreeNot of int * Var.t * t0 * t0
  type t = { not : bool; t:t0 }

  let equals a b =
    a.not = b.not &&
    match a.t, b.t with
    | True, True -> true
    | Tree (id1, _, _, _), Tree (id2, _, _, _)
    | TreeNot (id1, _, _, _), TreeNot (id2, _, _, _) -> id1 = id2
    | _ -> false

  let not' t = {t with not = not t.not }

  let t = { t = True; not = false }
  let f = { t = True; not = true }

  module W = Weak.Make(struct
    type t = t0
    
    let id t = match t with
    | True -> 0
    | TreeNot (id, _,_,_)
    | Tree (id, _, _, _) -> id

    let hash t = match t with
    | True -> 0
    | TreeNot (_, var, a, b)
    | Tree (_, var, a, b) -> Hashtbl.hash (var, id a, id b)

    let equal0 t0 t1 = match t0, t1 with
    | True, True -> true
    | Tree (id1, _, _, _), Tree (id2, _, _, _)
    | TreeNot (id1, _, _, _), TreeNot(id2, _, _, _) -> id1 = id2
    | _ -> false

    let equal t0 t1 = match t0, t1 with
    | True, True -> true
    | Tree (_, v1, iftrue1, iffalse1), Tree (_, v2, iftrue2, iffalse2) ->
        Var.equal v1 v2 && equal0 iftrue1 iftrue2 && equal0 iffalse1 iffalse2
    | TreeNot (_, v1, iftrue1, iffalse1), TreeNot (_, v2, iftrue2, iffalse2) ->
        Var.equal v1 v2 && equal0 iftrue1 iftrue2 && equal0 iffalse1 iffalse2
    | _ -> false
  end)

  let cache = W.create 1000

  let tree id v t f = Tree (id, v, t, f)
  let treenot id v t f = TreeNot (id, v, t, f)

  let link var iftruenot iftruet iffalsenot iffalset =
    if iftruet == iffalset && iftruenot = iffalsenot then {not=iftruenot; t= iftruet}
    else let n, iffalsenot = if iftruenot
    then true, not iffalsenot
    else false, iffalsenot in
    let cons = if iffalsenot then treenot else tree in
    let bdd = cons 0 var iftruet iffalset in
    try { t = W.find cache bdd; not = n }
    with Not_found ->
      let id = next () in 
      let bdd = cons id var iftruet iffalset in
      begin
        W.add cache bdd;
        { t=bdd; not=n }
      end

  let linkt v iftrue iffalse =
    link v iftrue.not iftrue.t iffalse.not iffalse.t

  let asserttrue v = link v false True true True
  let assertfalse v = link v true True false True

  let assertvar v = function true -> asserttrue v | false -> assertfalse v

  let equal_var v1 v2 =
    match Var.compare v1 v2 with
    | 0 -> t
    | -1 -> linkt v1 (asserttrue v2) (assertfalse v2)
    | 1 -> linkt v2 (asserttrue v1) (assertfalse v1)
    | _ -> assert false

  let (&&&) a b =
    let cache = Hashtbl.create 1000 in
    let rec op nota notb a b = match a, b with
      | x, True -> if notb then f else {not=nota; t=a}
      | True, x -> if nota then f else {not=notb; t=b}
      | Tree(id1, v1, iftrue1, iffalse1), Tree(id2, v2, iftrue2, iffalse2) ->
          merge id1 id2 nota notb nota notb a b v1 v2 iftrue1 iftrue2 iffalse1 iffalse2
      | TreeNot(id1, v1, iftrue1, iffalse1), Tree(id2, v2, iftrue2, iffalse2) ->
          merge id1 id2 nota notb (not nota) notb a b v1 v2 iftrue1 iftrue2 iffalse1 iffalse2
      | Tree(id1, v1, iftrue1, iffalse1), TreeNot(id2, v2, iftrue2, iffalse2) ->
          merge id1 id2 nota notb nota (not notb) a b v1 v2 iftrue1 iftrue2 iffalse1 iffalse2
      | TreeNot(id1, v1, iftrue1, iffalse1), TreeNot(id2, v2, iftrue2, iffalse2) ->
          merge id1 id2 nota notb (not nota) (not notb) a b v1 v2 iftrue1 iftrue2 iffalse1 iffalse2
    and merge id1 id2 nota notb notfa notfb a b v1 v2 iftrue1 iftrue2 iffalse1 iffalse2 =
      if id1 = id2 then
        if nota = notb then {not=nota; t=a}
        else f
      else
      match Var.compare v1 v2 with
      | 0 ->
          let k = if id1 < id2 then id1, id2, notfa, notfb else id2, id1, notfb, notfa in
          begin try Hashtbl.find cache k
          with Not_found ->
            let o = linkt v1 (op nota notb iftrue1 iftrue2) (op notfa notfb iffalse1 iffalse2)
            in Hashtbl.add cache k o;
            o
          end
      | -1 -> linkt v1 (op nota notb iftrue1 b) (op notfa notb iffalse1 b)
      | 1 -> linkt v2 (op nota notb a iftrue2) (op nota notfb a iffalse2)
      | _ -> assert false
    in op a.not b.not a.t b.t

  let (|||) a b = not' (not' a &&& not' b)

  let sort li =
    let compare a b = match a.t, b.t with
    | True, True -> 0
    | True, _ -> 1
    | _, True -> -1
    | (TreeNot (_, v1, _, _) | Tree (_, v1, _, _)),
        (TreeNot (_, v2, _, _) | Tree (_, v2, _, _)) -> - Var.compare v1 v2
    in List.sort compare li
      
  let conj li = (* &&& *)
    match sort li with
    | [] -> assert false
    | hd::tl -> List.fold_left (&&&) hd tl

  let disj li = (* || *)
    match sort li with
    | [] -> assert false
    | hd::tl -> List.fold_left (|||) hd tl

  let fetch get x =
    let rec f n x = match x with
    | True -> n
    | Tree (_, v, iftrue, iffalse) ->
        if get v then f n iftrue else f n iffalse
    | TreeNot (_, v, iftrue, iffalse) ->
        if get v then f (not n) iftrue else f n iffalse
    in f x.not x.t

  let pres_lien f t = match t with
    | True -> Format.fprintf f "True"
    | TreeNot (_, var, _, _)
    | Tree (_, var, _, _) -> Var.pp f var

  let pp_lien f = function
    | True -> Format.fprintf f "True"
    | TreeNot (id, _, _, _)
    | Tree (id, _, _, _) -> Format.fprintf f "%d" id

  let rec pp_vars cache f t =
    if not(Hashtbl.mem cache t ) then
      begin
        Hashtbl.add cache t ();
        match t with
        | Tree (_, _, iftrue, iffalse) ->
            Format.fprintf f "%a [label=\"%a\"];@\n%a%a" pp_lien t pres_lien t
              (pp_vars cache) iftrue
                  (pp_vars cache) iffalse
        | _ -> Format.fprintf f "%a [label=\"%a\"];@\n" pp_lien t pres_lien t
      end


  let rec pp_links cache f t =
    match t with
    | Tree (id, _, iftrue, iffalse) ->
        if not(Hashtbl.mem cache id) then
          begin
            Hashtbl.add cache id ();
            Format.fprintf f "%a -> %a [arrowhead=box];@\n%a -> %a [arrowhead=obox];@\n%a%a"
              pp_lien t pp_lien iftrue
                  pp_lien t pp_lien iffalse
                      (pp_links cache) iftrue
                          (pp_links cache) iffalse
          end
    | TreeNot (id, _, iftrue, iffalse) ->
        if not(Hashtbl.mem cache id) then
          begin
            Hashtbl.add cache id ();
            Format.fprintf f "%a -> %a [arrowhead=box];@\n%a -> %a [arrowhead=obox];@\n%a%a"
              pp_lien t pp_lien iftrue
                  pp_lien t pp_lien iffalse
                      (pp_links cache) iftrue
                          (pp_links cache) iffalse
          end
    | _ -> ()

  let pp f t = 
    let cachevars = Hashtbl.create hashtbl_size in
    let cachelinks = Hashtbl.create hashtbl_size in
    Format.fprintf f "%a%a" (pp_vars cachevars) t.t (pp_links cachelinks) t.t

  let rename_variables map l =
    let cache = Hashtbl.create hashtbl_size in
    let rec transform n l = match l with
    | True -> if n then f else t
    | Tree(id, v, iftrue, iffalse) -> begin try Hashtbl.find cache (n, id)
    with Not_found ->
      let iftrue = transform n iftrue
      and iffalse = transform n iffalse in
      let o =
        let v' = try VarsMap.find v map
        with Not_found -> v in
        linkt v' iftrue iffalse
      in begin
        Hashtbl.add cache (n, id) o;
        o
      end end
    | TreeNot (id, v, iftrue, iffalse) ->
        try Hashtbl.find cache (n, id)
        with Not_found ->
          let iftrue = transform n iftrue
          and iffalse = transform (not n) iffalse in
          let o =
            let v' = try VarsMap.find v map
            with Not_found -> v in
            linkt v' iftrue iffalse
          in begin
            Hashtbl.add cache (n, id) o;
            o
          end
    in transform l.not l.t

  let remove_variables set l =
    let cache = Hashtbl.create hashtbl_size in
    let rec transform n l = match l with
    | True -> if n then f else t
    | Tree(id, v, iftrue, iffalse) ->
        begin try Hashtbl.find cache (n, id)
        with Not_found ->
          let iftrue = transform n iftrue
          and iffalse = transform n iffalse in
          let o =
            if VarsSet.mem v set then iftrue ||| iffalse
            else
              linkt v iftrue iffalse
          in begin
            Hashtbl.add cache (n, id) o;
            o
          end
        end
    | TreeNot(id, v, iftrue, iffalse) ->
        begin try Hashtbl.find cache (n, id)
        with Not_found ->
          let iftrue = transform n iftrue
          and iffalse = transform (not n) iffalse in
          let o =
            if VarsSet.mem v set then iftrue ||| iffalse
            else
              linkt v iftrue iffalse
          in begin
            Hashtbl.add cache (n, id) o;
            o
          end
        end
    in transform l.not l.t

  let count_nodes t =
    let cache = Hashtbl.create hashtbl_size in
    let rec transform t = match t with
    | True -> 0
    | TreeNot(id, v, iftrue, iffalse)
    | Tree(id, v, iftrue, iffalse) ->
        if Hashtbl.mem cache id
        then 0
        else begin
          Hashtbl.add cache id 0;
          1 + transform iftrue + transform iffalse
        end
    in transform t.t


  let count vars t =
    let cache = Hashtbl.create hashtbl_size in
    let vars = List.sort Var.compare vars in
    let rec count n vars t = match vars, t with
    | li, True -> if n then 0 else 2 ** (List.length li)
    | [], TreeNot(_,_,_,_)
    | [], Tree(_,_,_,_) -> assert false
    | hd::tl, Tree(id, v, iftrue, iffalse) ->
        if Var.compare hd v = 0 then
        try Hashtbl.find cache id
        with Not_found ->
          let c = count n tl iftrue + count n tl iffalse
          in begin
            Hashtbl.add cache id c;
            c
          end
        else 2 * count n tl t
    | hd::tl, TreeNot(id, v, iftrue, iffalse) ->
        if Var.compare hd v = 0 then
        try Hashtbl.find cache id
        with Not_found ->
          let c = count n tl iftrue + count (not n) tl iffalse
          in begin
            Hashtbl.add cache id c;
            c
          end
        else 2 * count n tl t
    in count t.not vars t.t

  let iter f vars t =
    let vars = List.sort Var.compare vars in
    let rec iter n acc vars t = match vars, t with
    | [], True -> if not n then f acc
    | hd::tl, True ->
        if not n then begin
          iter n ((hd, true)::acc) tl t;
          iter n ((hd, false)::acc) tl t
        end
    | [], TreeNot(_,_,_,_)
    | [], Tree(_,_,_,_) -> assert false
    | hd::tl, Tree(_, v, iftrue, iffalse) ->
        if Var.compare hd v = 0 then
         begin
           iter n ((hd, true)::acc) tl iftrue;
           iter n ((hd, false)::acc) tl iffalse;
         end
        else
          begin iter n ((hd, true)::acc) tl t;
            iter n ((hd, false)::acc) tl t
          end
    | hd::tl, TreeNot(_, v, iftrue, iffalse) ->
        if Var.compare hd v = 0 then
         begin
           iter n ((hd, true)::acc) tl iftrue;
           iter (not n) ((hd, false)::acc) tl iffalse;
         end
        else
          begin iter n ((hd, true)::acc) tl t;
            iter n ((hd, false)::acc) tl t
          end
    in iter t.not [] vars t.t

end

module CharVar = struct
  type t = char
  let pp f c = Format.fprintf f "%c" c
  let compare = compare
  let equal a b = a = b
end
(*
let test =
  let module CharRobdd = RobddNot(CharVar) in
  let open CharRobdd in
  let a = asserttrue 'a' in
  let b = asserttrue 'b' in
  let c = asserttrue 'c' in
  let d = asserttrue 'd' in
  let allvars = ['a'; 'b'; 'c'; 'd'] in
  iter (fun li ->
    List.iter (fun (v, b) -> Format.printf "%a %b; " CharVar.pp v b) li;
    Format.printf "\n";
               )  allvars ( c &&& (a ||| b) &&& (b &&& d));
  Format.printf "\n";
  exit 0 *)


module FourInARowCase = struct
  type t = int * int * bool * int
  let make board color x y = (x, y, color, board)
  let pp f (x, y, color, board) = Format.fprintf f "(%d, %b, %i, %i)" board color x y
  let compare (x1, y1, color1, board1) (x2, y2, color2, board2) =
(*  compare  (x1, y1, color1, board1) (x2, y2, color2, board2) *)

    let m1 = morton x1 y1
    and m2 = morton x2 y2 in
    let c = compare m1 m2 in
    if c = 0 then compare (color1, board1) (color2, board2)
    else c

  let equal a b = a = b
end

module F = RobddNot(FourInARowCase)

let won gravity sx sy aligned =
  let open F in
  let cases plateau color = Array.init sx (fun x ->
    Array.init sy (fun y ->
      let var = FourInARowCase.make plateau color x y
      in asserttrue var))
  in
  let whites = cases 0 true
  and blacks = cases 0 false
  and allx = 0 -- (sx - 1)
  and ally = 0 -- (sy - 1) in
  let empty = Array.init sx (fun x ->
    Array.init sy (fun y ->
      let varb = FourInARowCase.make 0 true x y
      and varn = FourInARowCase.make 0 false x y
      in assertfalse varb &&& assertfalse varn))
  in
  let full = Array.init sx (fun x ->
    Array.init sy (fun y ->
      let varb = FourInARowCase.make 0 true x y
      and varn = FourInARowCase.make 0 false x y
      in asserttrue varb ||| asserttrue varn))
  in
  let allcases = List.flatten (List.map (fun x -> List.map (fun y -> x, y) ally) allx) in
  let coherent board =
    let case_content = List.map (fun (x, y) ->
      let color1 = FourInARowCase.make board true x y in
      let color2 = FourInARowCase.make board false x y in
      not' (asserttrue color1 &&& asserttrue color2)) allcases in
    if gravity then
      let coherent_gravity = List.flatten (List.map (fun x ->
        List.map (fun y ->
          let color1_y = FourInARowCase.make board true x y in
          let color2_y = FourInARowCase.make board false x y in
          let y2 = y + 1 in
          let color1_y2 = FourInARowCase.make board true x y2 in
          let color2_y2 = FourInARowCase.make board false x y2 in
          not' (assertfalse color1_y &&& assertfalse color2_y &&&
                (asserttrue color1_y2 ||| asserttrue color2_y2))
                 ) (0 -- (sy - 2))) allx)
      in List.append case_content coherent_gravity |> conj
    else case_content |> conj
  in
  let coherent0 = coherent 0 in
  let coherent1 = coherent 1 in
  Format.printf "coherent0 : %d nodes\n%!" (count_nodes coherent0);
  let start_aligned_y = 0 -- (sy - aligned) in
  let start_aligned_x = 0 -- (sx - aligned) in
  let won_horizontal color =
    let aligned_x = List.map (fun start_x ->
      start_x -- (start_x + aligned - 1)) start_aligned_x in
    List.map (fun y -> List.map (fun lix ->
      conj (List.map (fun x -> color.(x).(y)) lix)) aligned_x) ally |> List.flatten in
  let won_vertical color =
    let aligned_y = List.map (fun start_y ->
      start_y -- (start_y + aligned - 1)) start_aligned_y in
    List.map (fun x -> List.map (fun liy ->
      conj (List.map (fun y -> color.(x).(y)) liy)) aligned_y) allx |> List.flatten in
  let won_diag1 color =
    List.map (fun x ->
      List.map (fun y ->
        conj (List.map (fun d -> color.(x + d).(y + d)) (0 -- (aligned - 1)))
               ) start_aligned_y
             ) start_aligned_x |> List.flatten in
  let won_diag2 color =
    List.map (fun x ->
      List.map (fun y ->
        conj (List.map (fun d -> color.(x + d).(y + aligned - 1 - d)) (0 -- (aligned - 1)))
               ) start_aligned_y
             ) start_aligned_x |> List.flatten in
  let won color = coherent0 &&& disj ( List.flatten
      [ won_horizontal color; won_vertical color; won_diag1 color; won_diag2 color]) in
  let prop_full = List.map (fun (x, y) -> full.(x).(y)) allcases |> conj in
  let won_whites0 = won whites in
  let won_blacks0 = won blacks in
  Format.printf "won_whites0 : %d nodes\n%!" (count_nodes won_whites0);
  let won_whites = won_whites0 &&& not' won_blacks0 in
  let won_blacks = won_blacks0 &&& not' won_whites0 in
  let draw = coherent0 &&& prop_full &&& (not' (won_whites0 ||| won_blacks0)) in
  Format.printf "draw : %d nodes\n%!" (count_nodes draw);
  let ended = prop_full ||| won_whites ||| won_blacks in
  Format.printf "ended : %d nodes\n%!" (count_nodes draw);

(*  Format.printf "@[<v 2>digraph draw {@\n%a@]@\n}\n" pp draw ; *)
  let transition color =
    let coups = List.map (fun (x, y) ->
      let case0 = FourInARowCase.make 0 color x y
      and case1 = FourInARowCase.make 1 color x y
      and case0_o = FourInARowCase.make 0 (not color) x y
      and case1_o = FourInARowCase.make 1 (not color) x y
      in (assertfalse case1) :: (asserttrue case0)
      :: (assertfalse case0_o) :: (assertfalse case1_o) ::
      List.flatten (List.map (fun (x', y') ->
        if x' = x && y' = y then [] else
        let case0 = FourInARowCase.make 0 color x' y'
        and case1 = FourInARowCase.make 1 color x' y'
        and case0_o = FourInARowCase.make 0 (not color) x' y'
        and case1_o = FourInARowCase.make 1 (not color) x' y'
        in [equal_var case0 case1; equal_var case0_o case1_o]) allcases) |> conj) allcases
    in conj [coherent0; coherent1; disj coups]
  in
  let vars_toremove board = List.map (fun (x, y) ->
    [ FourInARowCase.make board true x y;
      FourInARowCase.make board false x y
    ]) allcases |> List.flatten |> VarsSet.from_list in
  let vars_rename_map from to_= List.map (fun (x, y) ->
    [ FourInARowCase.make from true x y, FourInARowCase.make to_ true x y;
      FourInARowCase.make from false x y, FourInARowCase.make to_ false x y
    ]) allcases |> List.flatten |> VarsMap.from_list in
  let vars_rename_map1to0 = vars_rename_map 1 0 in
  let vars_rename_map0to1 = vars_rename_map 0 1 in
  let vars_toremove0 = vars_toremove 0 in
  let vars_toremove1 = vars_toremove 1 in
  let before transition state =
    not' ended &&&
    rename_variables vars_rename_map1to0
      (remove_variables vars_toremove0 (state &&& transition)) in
  let after transition state = remove_variables vars_toremove1
      ((rename_variables vars_rename_map0to1 state) &&& transition) in
  let transition_whites = transition true
  and transition_blacks = transition false in
  Format.printf "transition_whites : %d nodes\n%!" (count_nodes transition_whites);
  let allvars = 
    List.append
      (List.map (fun (x,y) -> FourInARowCase.make 0 true x y) allcases)
      (List.map (fun (x,y) -> FourInARowCase.make 0 false x y) allcases)
  in
  let initial_board = List.map (fun (x, y) -> empty.(x).(y)) allcases |> conj in
  let rec allstates current current_transition next_transition won_current won_other draw out =
    Printf.printf "current : %d nodes\n%!" (count_nodes current);
      let next = after current_transition current in
      let next_and_won_current = next &&& won_current in
      let next_and_won_other = next &&& won_other in
      let next_and_draw = next &&& draw in
      let next = next &&& not' (disj [won_current; won_other; draw]) in
      let out = (next_transition, next, next_and_won_current, next_and_won_other, next_and_draw) :: out in
      if equals next f then out
      else allstates next next_transition current_transition won_other won_current draw out
  in
  let debug t = iter (fun li ->
          let tab = Array.make_matrix sx sy ' ' in
          List.iter (fun ((x, y, color, board), b) ->
            if b then tab.(x).(y) <- if color then 'X' else 'O'
                    ) li;
          Array.iter (fun t ->
            Format.printf "@[<h>//";
            Array.iter (fun c -> Format.printf "%c|" c) t;
            Format.printf "\n") tab;
          Format.printf "\n";
             ) allvars t in
  let negamax = function
    | (_, states, won, lost, draw) :: tl ->
        let rev, won, lost, draw, _, _, _ = List.fold_left
            (fun (rev, allwon, alllost, alldraw, nextwon, nextlost, nextdraw) (transition, states, won, lost, draw) ->
              let states_draw = states &&& before transition nextdraw in
              let states_won = states &&& before transition nextwon in
              let states_lost = states &&& before transition nextlost in
              Printf.printf "allwon : %d nodes alllost : %d alldraw : %d\n%!"
                (count_nodes allwon)
                (count_nodes alllost)
                (count_nodes alldraw);
              let states_lost = states_lost &&& not' (states_won ||| states_draw) in
              let states_draw = states_draw &&& not' states_won in
              (not rev,
               alllost ||| states_lost, allwon ||| states_won, alldraw ||| states_draw,
               lost ||| states_lost, won ||| states_won, draw ||| states_draw)
            ) (false, f, f, f, won, lost, draw) tl
        in if rev then lost, won, draw
        else won, lost, draw
    | [] -> assert false
  in
  let li = allstates initial_board transition_whites transition_blacks won_whites won_blacks draw [(transition_whites, initial_board, f, f, f)]
  in debug, allvars, li, negamax li

type case = Computer | Human | Empty
let main =
  let sx, sy, size = 3, 3, 3 in
  let debug, allvars, li, (won, lost, draw) = won false sx sy size in
  Format.printf "%10s %14s %15s %15s\n" "states" "won" "lost" "draw";
  List.iter (fun (_, states, won, lost, draw) ->
    Format.printf "%10d %14d %15d %15d\n" (F.count allvars states)
      (F.count allvars won)
      (F.count allvars lost)
      (F.count allvars draw);
    ) li;
  Format.printf "NEGAMAX => won:%10d lost:%10d draw:%10d\n"
    (F.count allvars won)
    (F.count allvars lost)
    (F.count allvars draw);
()
(*
  let tab = Array.make_matrix sx sy Empty in
  let values (x, y, color, board) =
    assert (board = 0);
    tab.(x).(y) = if color then Computer else Human
  in while true do
    for y = 0 to sy - 1 do
      Format.printf "//";
    for x = 0 to sx - 1 do
      Format.printf (match tab.(x).(y) with
      | Computer -> " X |"
      | Human -> " O |"
      | Empty -> "   |")
    done;
      Format.printf "\n"
    done;
    Format.printf "draw : %b, lost : %b, won : %b\n%!"
      (F.fetch values draw)
      (F.fetch values lost)
      (F.fetch values won);
  Scanf.scanf "%d, %d, %b\n"
      (fun x y b ->
        tab.(x).(y) <- if b then Computer else Human
      );
  done
*)

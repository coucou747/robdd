open Util

(* Profiling facultatif de la quantification existentielle. Les compteurs sont
   globaux au processus et ne coûtent rien lorsqu'ils ne sont pas activés. *)
let remove_profile_enabled = ref false
let remove_profile_data = Array.make 7 0L
let remove_profile_now_ns () = Int64.of_float (Unix.gettimeofday () *. 1e9)
let remove_profile_reset () =
  Array.fill remove_profile_data 0 (Array.length remove_profile_data) 0L;
  remove_profile_enabled := true
let remove_profile_stop () = remove_profile_enabled := false
let remove_profile_snapshot () = Array.copy remove_profile_data

module Make (Var : Intf.Variable) = struct

  module VarsSet = struct
    include Set.Make(Var)
    let from_list li = List.fold_left (fun acc key -> add key acc) empty li
  end
  module VarsMap = struct
    include Map.Make(Var)
    let from_list li = List.fold_left (fun acc (key, v) -> add key v acc) empty li
  end

  type var = Var.t

  type t0 = True
    | Tree of int * Var.t * t0 * bool * t0

  type t = { not : bool; t:t0 }

  module Node_count = Count_nodes.Make(struct
    type t=t0
    type key=int
    let key=function True -> None | Tree(id,_,_,_,_) -> Some id
    let children=function Tree(_,_,yes,_,no) -> yes,no | True -> assert false
  end)
  let count_nodes a = Node_count.count_nodes a.t

  let equals a b =
    a.not = b.not &&
    match a.t, b.t with
    | True, True -> true
    | Tree (id1, _, _, _, _), Tree (id2, _, _, _, _) -> id1 = id2
    | _ -> false

  let not' t = {t with not = not t.not }

  let t = { t = True; not = false }
  let f = { t = True; not = true }

 module F = struct
    type t = t0
    
    let id t = match t with
    | Tree (id, _, _, _, _) -> id
    | True -> -1

    let hash t = match t with
    | True -> 0
    | Tree (_, var, a, not, b) -> Hashtbl.hash (var, id a, not, id b)

    let equal0 t0 t1 = match t0, t1 with
    | True, True -> true
    | Tree (id1, _, _, _, _), Tree (id2, _, _, _, _) -> id1 = id2
    | _ -> false

    let equal t0 t1 = match t0, t1 with
    | True, True -> true
    | Tree (_, v1, iftrue1, n1, iffalse1), Tree (_, v2, iftrue2, n2, iffalse2) ->
        n1 = n2 && Var.equal v1 v2 && equal0 iftrue1 iftrue2 && equal0 iffalse1 iffalse2
    | _ -> false
  end
  module W = Weak.Make(F)
  module H = Hashtbl.Make(F)

  let cache = H.create hashtbl_size
  let cache_old = H.create hashtbl_size

  let gc_pass = ref 0

  let link var iftruenot iftruet iffalsenot iffalset =
    if iftruet == iffalset && iftruenot = iffalsenot then {not=iftruenot; t= iftruet}
    else let iffalsenot = iftruenot <> iffalsenot in
    let bdd = Tree( 0, var, iftruet, iffalsenot, iffalset) in
    try { t = H.find cache bdd; not = iftruenot }
    with Not_found ->
      try { t = H.find cache_old bdd; not = iftruenot }
      with Not_found ->
      let id = next () in 
      let bdd = Tree( id, var, iftruet, iffalsenot, iffalset) in
      begin
        begin
          if H.length cache > lim_generation then
            let cache_weak = W.create hashtbl_size in
            begin
              gc_pass := !gc_pass + 1;
              Format.eprintf "GARBAGE COLLECTION :\n%!";
              H.iter (fun _ bdd -> W.add cache_weak bdd) cache;
              H.clear cache;
              if !gc_pass mod 5 == 1 then begin
                Format.eprintf "MAJOR GARBAGE COLLECTION :\n%!";
                H.iter (fun _ bdd -> W.add cache_weak bdd) cache_old;
                H.clear cache_old;
              end;
              Format.eprintf "GC START\n%!";
              Gc.full_major ();
              Format.eprintf "GC END\n%!";
              W.iter (fun bdd -> H.add cache_old bdd bdd) cache_weak;
              Format.eprintf "GARBAGE COLLECTION OK\n%!";
            end
        end;
        H.add cache bdd bdd;
        { t=bdd; not=iftruenot }
      end

  let linkt v iftrue iffalse =
    link v iftrue.not iftrue.t iffalse.not iffalse.t

  let asserttrue v = link v false True true True
  let assertfalse v = link v true True false True

  let assertvar v = function true -> asserttrue v | false -> assertfalse v

  let equal_var v1 v2 =
    match Var.compare v1 v2 with
    | 0 -> t
    | c when c < 0 -> linkt v1 (asserttrue v2) (assertfalse v2)
    | _ -> linkt v2 (asserttrue v1) (assertfalse v1)

  let rec op cache nota notb a b =
    if !remove_profile_enabled then
      remove_profile_data.(5) <- Int64.succ remove_profile_data.(5);
    match a, b with
  | _, True -> if notb then f else {not=nota; t=a}
  | True, _ -> if nota then f else {not=notb; t=b}
  | Tree(id1, v1, iftrue1, treenot1, iffalse1), Tree(id2, v2, iftrue2, treenot2, iffalse2) ->
      merge cache id1 id2 nota notb (treenot1 <> nota) (treenot2 <> notb) a b v1 v2 iftrue1 iftrue2 iffalse1 iffalse2
  and merge cache id1 id2 nota notb notfa notfb a b v1 v2 iftrue1 iftrue2 iffalse1 iffalse2 =
    if id1 = id2 then
      if nota = notb then {not=nota; t=a}
      else f
    else
      let k = if id1 < id2 then id1, id2, nota, notb else id2, id1, notb, nota in
      if !remove_profile_enabled then
        remove_profile_data.(6) <- Int64.succ remove_profile_data.(6);
      try Hashtbl.find cache k
      with Not_found ->
        let o = match Var.compare v1 v2 with
        | 0 ->linkt v1 (op cache nota notb iftrue1 iftrue2) (op cache notfa notfb iffalse1 iffalse2)
        | c when c < 0 -> linkt v1 (op cache nota notb iftrue1 b) (op cache notfa notb iffalse1 b)
        | _ -> linkt v2 (op cache nota notb a iftrue2) (op cache nota notfb a iffalse2)
        in Hashtbl.add cache k o;
        o

  let (&&&) a b =
    let cache = Hashtbl.create hashtbl_size
    in op cache a.not b.not a.t b.t

  let (|||) a b =
    let cache = Hashtbl.create hashtbl_size
    in not' (op cache (not a.not) (not b.not) a.t b.t)

  let sort li =
    let rec compare a b = match a, b with
    | True, True -> 0
    | True, _ -> 1
    | _, True -> -1
    | Tree (_, v1, if1,_, else1), Tree (_, v2, if2, _, else2) ->
        let o = - Var.compare v1 v2
        in if o = 0 then
          let o = compare if1 if2 in
          if o = 0 then compare else1 else2
          else o
        else o
    in let compare a b = compare a.t b.t
    in List.sort compare li
      
  let conj li = (* &&& *)
    match sort li with
    | [] -> assert false
    | hd::tl -> 
        let cache = Hashtbl.create hashtbl_size in
        List.fold_left (fun a b -> op cache a.not b.not a.t b.t) hd tl

  let disj li = (* || *)
    match sort li with
    | [] -> assert false
    | hd::tl ->
        let cache = Hashtbl.create hashtbl_size in
        not' (List.fold_left (fun a b -> op cache a.not (not b.not) a.t b.t) (not' hd) tl)

  let fetch get x =
    let rec f n x = match x with
    | True -> not n
    | Tree (_, v, iftrue, fnot, iffalse) ->
        if get v then f n iftrue else f (n <> fnot) iffalse
    in f x.not x.t

  let rename_variables map l =
    let cache = Hashtbl.create hashtbl_size in
    let rec transform n l = match l with
    | True -> if n then f else t
    | Tree(id, v, iftrue, treenot, iffalse) -> try Hashtbl.find cache (n, id)
    with Not_found ->
      let iftrue = transform n iftrue
      and iffalse = transform (n <> treenot) iffalse in
      let o =
        let v' = try VarsMap.find v map
        with Not_found -> v in
        linkt v' iftrue iffalse
      in begin
        Hashtbl.add cache (n, id) o;
        o
      end
    in transform l.not l.t

  let swap_adjacent map l =
    VarsMap.iter (fun v w -> match VarsMap.find_opt w map with
      | Some back when Var.equal back v -> ()
      | _ -> invalid_arg "swap_adjacent : correspondance non réciproque") map;
    let cache = Hashtbl.create hashtbl_size in
    let rec transform n l = match l with
    | True -> if n then f else t
    | Tree(id, v, iftrue, treenot, iffalse) -> try Hashtbl.find cache (n, id)
    with Not_found ->
      let iftrue = transform n iftrue
      and iffalse = transform (n <> treenot) iffalse in
      let o =
        let v' = try VarsMap.find v map
        with Not_found -> invalid_arg "swap_adjacent : variable sans correspondance" in
        (asserttrue v' &&& iftrue) ||| (assertfalse v' &&& iffalse)
      in begin
        Hashtbl.add cache (n, id) o;
        o
      end
    in transform l.not l.t

  let polarity_flip vars bdd =
    let selected = VarsSet.from_list vars in
    if VarsSet.is_empty selected then bdd else
    let cache = Hashtbl.create hashtbl_size in
    let rec flip a =
      let result = match a.t with
        | True -> t
        | Tree (id, v, yes, no_not, no) ->
            match Hashtbl.find_opt cache id with
            | Some result -> result
            | None ->
                let yes = flip { t = yes; not = false }
                and no = flip { t = no; not = no_not } in
                let result = if VarsSet.mem v selected then linkt v no yes else linkt v yes no in
                Hashtbl.add cache id result;
                result
      in if a.not then not' result else result
    in flip bdd

  let remove_variables set l =
    let profiling = !remove_profile_enabled in
    let started = if profiling then remove_profile_now_ns () else 0L in
    let cache = Hashtbl.create hashtbl_size in
    (* Tous les OR dus à la quantification partagent le même cache d'opération,
       comme le cache AND natif ouvert autour du parcours dans C68. *)
    let op_cache = Hashtbl.create hashtbl_size in
    let quantify_or a b =
      if not profiling then not' (op op_cache (not a.not) (not b.not) a.t b.t)
      else begin
        let op_started = remove_profile_now_ns () in
        remove_profile_data.(2) <- Int64.succ remove_profile_data.(2);
        let result = not' (op op_cache (not a.not) (not b.not) a.t b.t) in
        remove_profile_data.(4) <- Int64.add remove_profile_data.(4)
          (Int64.sub (remove_profile_now_ns ()) op_started);
        result
      end
    in
    let rec transform n l = match l with
    | True -> if n then f else t
    | Tree(id, v, iftrue, treenot, iffalse) ->
        begin try Hashtbl.find cache (n, id)
        with Not_found ->
          let iftrue = transform n iftrue
          and iffalse = transform (n <> treenot) iffalse in
          let o =
            if VarsSet.mem v set then quantify_or iftrue iffalse
            else
              linkt v iftrue iffalse
          in begin
            Hashtbl.add cache (n, id) o;
            o
          end
        end
    in
    let result = transform l.not l.t in
    if profiling then begin
      remove_profile_data.(0) <- Int64.succ remove_profile_data.(0);
      remove_profile_data.(1) <- Int64.add remove_profile_data.(1)
        (Int64.sub (remove_profile_now_ns ()) started)
    end;
    result

  let count vars t =
    let cache = Hashtbl.create hashtbl_size in
    let vars = List.sort Var.compare vars in
    let rec count n vars t = match vars, t with
    | li, True -> if n then 0 else 2 ** (List.length li)
    | [], Tree(_,_,_,_,_) -> assert false
    | hd::tl, Tree(id, v, iftrue, treenot, iffalse) ->
        if Var.compare hd v = 0 then
        try Hashtbl.find cache (n, id)
        with Not_found ->
          let c = count n tl iftrue + count (n <> treenot) tl iffalse
          in begin
            Hashtbl.add cache (n, id) c;
            c
          end
        else 2 * count n tl t
    in count t.not vars t.t

  module Exact = Count_exact.Make(Var)(struct
    type nonrec t=t
    type key=bool * int
    let key n= n.not, (match n.t with True -> -1 | Tree(id,_,_,_,_)->id)
    let view n=match n.t with True->`Terminal (not n.not)
      | Tree(_,v,y,flip,no)->`Node(v,{t=y;not=n.not},{t=no;not=(n.not<>flip)})
  end)
  let count_exact=Exact.count

  let iter f vars t =
    let vars = List.sort Var.compare vars in
    let rec iter n acc vars t = match vars, t with
    | [], True -> if not n then f acc
    | hd::tl, True ->
        if not n then begin
          iter n ((hd, true)::acc) tl t;
          iter n ((hd, false)::acc) tl t
        end
    | [], Tree(_,_,_,_,_) -> assert false
    | hd::tl, Tree(_, v, iftrue, treenot, iffalse) ->
        if Var.compare hd v = 0 then
         begin
           iter n ((hd, true)::acc) tl iftrue;
           iter (n <> treenot) ((hd, false)::acc) tl iffalse;
         end
        else
          begin iter n ((hd, true)::acc) tl t;
            iter n ((hd, false)::acc) tl t
          end
    in iter t.not [] vars t.t

  exception Flip_order

  let project_conjunction vars map a b =
    if VarsSet.is_empty vars && VarsMap.is_empty map then a &&& b
    else begin
      let last = match VarsSet.max_elt_opt vars, VarsMap.max_binding_opt map with
        | Some v, Some (w, _) -> if Var.compare v w > 0 then v else w
        | Some v, None | None, Some (v, _) -> v
        | None, None -> assert false in
      let projected = Hashtbl.create hashtbl_size in
      let boolean = Hashtbl.create hashtbl_size in
      let reduce_or a b = not' (op boolean (not a.not) (not b.not) a.t b.t) in
      let link =
        if VarsMap.is_empty map then linkt else
        fun va yes no ->
          let target=Option.value ~default:va (VarsMap.find_opt va map) in
          let ordered child = match child.t with
            | True -> true
            | Tree(_,v,_,_,_) -> Var.compare target v < 0 in
          if equals yes no then yes
          else if ordered yes && ordered no then linkt target yes no
          else raise Flip_order in
      let rec visit na nb a b =
        match a,b with
        | True, _ when na -> f
        | _, True when nb -> f
        | True, True -> t
        | _ when a == b && na <> nb -> f
        | _ ->
          let va =
            match a,b with
            | Tree(_,v,_,_,_), True | True, Tree(_,v,_,_,_) -> v
            | Tree(_,v,_,_,_), Tree(_,w,_,_,_) -> if Var.compare v w <= 0 then v else w
            | True, True -> assert false in
          if Var.compare va last > 0 then op boolean na nb a b
          else
            let ia=F.id a and ib=F.id b in
            let key=if ia<=ib then ia,ib,na,nb else ib,ia,nb,na in
            match Hashtbl.find_opt projected key with
            | Some result -> result
            | None ->
              let split n = function
                | Tree(_,v,yes,flip,no) when Var.equal v va -> yes,no,n<>flip
                | node -> node,node,n in
              let ay,an,nan=split na a and by,bn,nbn=split nb b in
              let yes=visit na nb ay by in
              let quantified=VarsSet.mem va vars in
              let result =
                if quantified && equals yes t then t
                else
                  let no=visit nan nbn an bn in
                  if quantified then reduce_or yes no else link va yes no in
              Hashtbl.add projected key result;
              result
      in
      (* The cache is local to one quantified set. Keep complement flags in
         the key because existential quantification does not commute with NOT. *)
      visit a.not b.not a.t b.t
    end

  let and_exists vars a b = project_conjunction vars VarsMap.empty a b

  let and_exists_flip vars map a b =
    try project_conjunction vars map a b with Flip_order ->
      (* An intermediate branch can still contain a variable that disappears
         when quantification merges the branches. Rename the final support. *)
      rename_variables map (and_exists vars a b)

end


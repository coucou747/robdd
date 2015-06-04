
module type RobddVar = sig
  type t
  val compare : t -> t -> int
  val pp : Format.formatter -> t -> unit
end

module type RoBddT = sig
  type t
  type var
  val not' : t -> t
  val t : t
  val f : t
  val asserttrue : var -> t
  val assertfalse : var -> t
  val conj : t list -> t
  val disj : t list -> t
  val (&&&) : t -> t -> t
  val (|||) : t -> t -> t
  val equal_var : var -> var -> t
  val pp : Format.formatter -> t -> unit
end

module Robdd (Var:RobddVar)
    : RoBddT with type var = Var.t = struct
  type t0 = True | False | Tree of Var.t * t * t
  and t = { id : int; t : t0 }
  type var = Var.t

  let cache = Hashtbl.create 1000

  let next =
    let r = ref 0 in
    fun () -> begin
      r := !r + 1;
      !r
    end

  (* TODO weak ptr *)
  let link var iftrue iffalse =
    if iftrue.id = iffalse.id then iftrue else
    try Hashtbl.find cache (var, iftrue.id, iffalse.id)
    with Not_found ->
      let id = next () in
      let bdd = {id; t=Tree (var, iftrue, iffalse) } in
      begin
        Hashtbl.add cache (var, iftrue.id, iffalse.id) bdd;
        bdd
      end

  let t = { id = -1; t = True }
  let f = { id = -2; t = False }

  (* TODO cache *)
  let rec not' l =
    match l.t with
    | True -> f
    | False -> t
    | Tree (v, iftrue, iffalse) -> link v (not' iftrue) (not' iffalse)
   
  let asserttrue v = link v t f
  let assertfalse v = link v f t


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

  (* TODO cache *)
  let rec (&&&) a b = match a.t, b.t with
  | True, _ -> b
  | _, True -> a
  | False, _ -> f
  | _, False -> f
  | Tree (v1, iftrue1, iffalse1), Tree(v2, iftrue2, iffalse2) ->
      match Var.compare v1 v2 with
      | 0 -> link v1 (iftrue1 &&& iftrue2) (iffalse1 &&& iffalse2)
      | 1 -> link v1 (iftrue1 &&& b) (iffalse1 &&& b)
      | -1 -> link v2 (iftrue2 &&& a) (iffalse2 &&& a)
      | _ -> assert false

  (* TODO cache *)
  let rec (|||) a b = match a.t, b.t with
  | True, _ -> t
  | _, True -> t
  | False, _ -> b
  | _, False -> a
  | Tree (v1, iftrue1, iffalse1), Tree(v2, iftrue2, iffalse2) ->
      match Var.compare v1 v2 with
      | 0 -> link v1 (iftrue1 ||| iftrue2) (iffalse1 ||| iffalse2)
      | 1 -> link v1 (iftrue1 ||| b) (iffalse1 ||| b)
      | -1 -> link v2 (iftrue2 ||| a) (iffalse2 ||| a)
      | _ -> assert false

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
    let cachevars = Hashtbl.create 1000 in
    let cachelinks = Hashtbl.create 1000 in
    Format.fprintf f "%a%a" (pp_vars cachevars) t (pp_links cachelinks) t

end 
module FourInARowCase = struct
  type t = int * int * bool
  let make color x y = (x, y, color)
  let pp f (x, y, color) = Format.fprintf f "(%b, %i, %i)" color x y
  let compare = compare
end

module F = Robdd(FourInARowCase)

let rec (--) a b = if a = b then [a] else a :: ((a+1) -- b);;

let won sx sy aligned =
  let open F in
  let cases color = Array.init sx (fun x ->
    Array.init sy (fun y ->
      let var = FourInARowCase.make color x y
      in asserttrue var))
  in
  let blancs = cases true
  and noirs = cases false
  and allx = 0 -- (sx - 1)
  and ally = 0 -- (sy - 1) in
  let vide = Array.init sx (fun x ->
    Array.init sy (fun y ->
      let varb = FourInARowCase.make true x y
      and varn = FourInARowCase.make false x y
      in assertfalse varb &&& assertfalse varn))
  in
  let pleine = Array.init sx (fun x ->
    Array.init sy (fun y ->
      let varb = FourInARowCase.make true x y
      and varn = FourInARowCase.make false x y
      in asserttrue varb ||| asserttrue varn))
  in
  let allcases = List.flatten (List.map (fun x -> List.map (fun y -> x, y) ally) allx) in
  let coherent1 = List.map (fun (x, y) -> not' (blancs.(x).(y) &&& noirs.(x).(y))) allcases in
  let coherent_gravity = List.flatten (List.map (fun x ->
    List.map (fun y ->
      let y2 = y + 1 in
      not' (vide.(x).(y) &&& pleine.(x).(y2))) (0 -- (sy - 2))) allx)
  in (List.append coherent1 coherent_gravity) |> conj

let main =
  Format.printf "@[<v 2>digraph coherent {@\n%a@]@\n}@\n" F.pp (won 2 2 2)

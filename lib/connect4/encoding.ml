(** A physical cell is [None] (empty), [Some true] (first player), or
    [Some false] (second player). Rows run from bottom to top. *)
type board = bool option array array

module type S = sig
  module Variable : Robdds.Intf.Variable with type t = Case.t
  module Indexed_with_copies
    (Size : sig val width : int val height : int end)
    (Copies : sig val copies : int end) : Robdds.Intf.IndexedVariable with type t = Case.t
  val requires_gravity : bool

  (** [variables width height copy], in a stable order shared by all copies.
      Böck uses only [Case.make copy false x y], with [0 <= y <= height].
      The color tag is constant; it does not introduce another variable. *)
  val variables : int -> int -> int -> Case.t list
  val renaming : int -> int -> int -> int -> (Case.t * Case.t) list
  val empty_assignment : Case.t -> bool

  (** [assignment cells copy] requires a physical board (with gravity for Böck). *)
  val assignment : board -> int -> Case.t -> bool
  val decode : int -> int -> int -> (Case.t -> bool) -> board option
  module Make (B : Robdds.Intf.S with type var = Case.t) : sig
    val domain : int -> int -> int -> B.t
    val empty : int -> int -> int -> B.t
    val occupied : int -> int -> int -> int -> int -> B.t
    val piece : int -> int -> int -> bool -> int -> int -> B.t
    (* Bit updates only; playability and gravity belong to Rules. *)
    val place : int -> int -> int -> int -> bool -> int -> int -> B.t
  end
end

let coords w h = List.concat (List.init w (fun x -> List.init h (fun y -> x,y)))
module Classic = struct
  module Variable = Case
  module Indexed_with_copies = Case.Indexed_with_copies
  let requires_gravity = false
  let variables w h b = List.concat (List.map (fun color ->
    List.map (fun (x,y) -> Case.make b color x y) (coords w h)) [true;false])
  let renaming w h a b = List.combine (variables w h a) (variables w h b)
  let empty_assignment _ = false
  let assignment cells board (_,x,y,color,b) = b=board && cells.(x).(y)=Some color
  let decode w h b get =
    let valid = ref true in
    let cells = Array.init w (fun x -> Array.init h (fun y ->
      match get (Case.make b true x y), get (Case.make b false x y) with
      | true,true -> valid := false; None
      | true,false -> Some true | false,true -> Some false | false,false -> None)) in
    if !valid then Some cells else None
  module Make(B:Robdds.Intf.S with type var=Case.t) = struct
    open B
    let domain w h b = conj (List.map (fun (x,y) ->
      not' (asserttrue (Case.make b true x y) &&& asserttrue (Case.make b false x y))) (coords w h))
    let empty w h b = conj (List.map assertfalse (variables w h b))
    let occupied _w _h b x y = asserttrue (Case.make b true x y) ||| asserttrue (Case.make b false x y)
    let piece _w _h b color x y = asserttrue (Case.make b color x y)
    let place w h after before color x y =
      conj (List.map (fun ((_,x',y',c,_) as a) ->
        if x=x' && y=y' then assertvar a (c=color)
        else equal_var a (Case.make before c x' y')) (variables w h after))
  end
end

module Bock_with_order (Order:Robdds.Intf.Variable with type t=Case.t) = struct
  module Variable = Order
  let requires_gravity = true
  let variables w h b = List.map (fun (x,y) -> Case.make b false x y) (coords w (h+1))
  let renaming w h a b = List.combine (variables w h a) (variables w h b)
  module Indexed_with_copies(Size:sig val width:int val height:int end)(Copies:sig val copies:int end) = struct
    include Order
    let () = if Copies.copies<>2 && Copies.copies<>3 then invalid_arg "nombre de copies"
    let indices =
      if Size.width<=0 || Size.height<=0 || Size.width>65536 || Size.height>=65536 ||
        Int64.mul (Int64.mul (Int64.of_int Size.width) (Int64.of_int (Size.height+1)))
          (Int64.of_int Copies.copies)>0x7fffffffL then invalid_arg "Bock : dimensions invalides";
      let vars=List.concat (List.init Copies.copies (variables Size.width Size.height)) |> List.sort compare in
      let n=List.length vars in
      let table=Hashtbl.create n in
      List.iteri (fun i v -> Hashtbl.add table v (n-1-i)) vars; table
    let index v=match Hashtbl.find_opt indices v with Some i->i | None->invalid_arg "Bock : variable hors du plateau"
  end
  let empty_assignment (_,_,y,_,_) = y=0
  let assignment cells board (_,x,y,_,b) =
    let height=Array.length cells.(x) in
    let top=ref 0 in
    while !top<height && cells.(x).(!top)<>None do incr top done;
    b=board && (y= !top || (y< !top && cells.(x).(y)=Some true))
  let decode w h b get =
    let valid=ref true in
    let cells=Array.init w (fun x ->
      let top=ref (-1) in
      for y=0 to h do if get (Case.make b false x y) then top:=y done;
      if !top<0 then valid:=false;
      Array.init h (fun y -> if y< !top then Some (get (Case.make b false x y)) else None)) in
    if !valid then Some cells else None
  module Make(B:Robdds.Intf.S with type var=Case.t) = struct
    open B
    let bit b x y = Case.make b false x y
    let domain w h b = conj (List.init w (fun x -> disj (List.init (h+1) (fun y -> asserttrue (bit b x y)))))
    let empty w h b = conj (List.map (fun ((_,_,y,_,_) as v) -> assertvar v (y=0)) (variables w h b))
    let occupied _w h b x y = disj (List.init (h-y) (fun d -> asserttrue (bit b x (y+1+d))))
    let piece w h b color x y = occupied w h b x y &&& assertvar (bit b x y) color
    let place w h after before color x y =
      conj (asserttrue (bit before x y) :: List.map (fun ((_,x',y',_,_) as a) ->
        if x=x' && y'=y then assertvar a color
        else if x=x' && y'=y+1 then asserttrue a
        else equal_var a (bit before x' y')) (variables w h after))
  end
end

module Bock = Bock_with_order(Case)

module Bock_columns = Bock_with_order(struct
  include Case
  (* Keep all heights of a column together, including its top sentinel bit.
     Copies remain interleaved at each height. Morton coordinates are ignored. *)
  let compare (_,x1,y1,c1,b1) (_,x2,y2,c2,b2) =
    Stdlib.compare (x1,y1,c1,b1) (x2,y2,c2,b2)
end)

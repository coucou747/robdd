(* One DAG, with a truth table at indices 0..5 and complemented edges above it.
   Independent axes repeat in the table, so leaves need no support metadata. *)
module Make (Var : Intf.IndexedVariable) : Intf.S with type var = Var.t = struct
  module VarsSet = struct
    include Set.Make(Var)
    let from_list = List.fold_left (fun set v -> add v set) empty
  end
  module VarsMap = struct
    include Map.Make(Var)
    let from_list entries = List.fold_left (fun map (v,x) -> add v x map) empty entries
  end

  type var = Var.t
  type t = Leaf of int64 | Edge of node * bool
  and node = { id:int; index:int; variable:var; high:t; low:t }

  let f=Leaf 0L and t=Leaf Int64.minus_one
  let equals a b =
    a==b || match a,b with
    | Leaf x,Leaf y -> Int64.equal x y
    | Edge (x,xn),Edge (y,yn) -> x==y && xn=yn
    | _ -> false
  let hash = function
    | Leaf bits -> Hashtbl.hash bits
    | Edge (n,negated) -> (n.id lsl 1) lor Bool.to_int negated
  let not' = function
    | Leaf bits -> Leaf (Int64.lognot bits)
    | Edge (node,negated) -> Edge (node,not negated)
  let inverted = function
    | Leaf bits -> Int64.logand bits 1L = 0L
    | Edge (_,negated) -> negated

  module Unique = Weak.Make(struct
    type t = node
    let equal a b = a.index=b.index && equals a.high b.high && equals a.low b.low
    let hash node = (node.index * 65599 + hash node.high) * 65599 + hash node.low
  end)
  module Unary = Hashtbl.Make(struct type nonrec t=t let equal=equals let hash=hash end)
  module Binary = Hashtbl.Make(struct
    type nonrec t=t*t
    let equal (a,b) (c,d) = (equals a c && equals b d) || (equals a d && equals b c)
    let hash (a,b) = let a=hash a and b=hash b in min a b * 65599 + max a b
  end)

  (* OR results are useful across successive AndExistsFlip calls. Keep only
     numeric identities in the keys and weakly reference the result, so this
     cache never keeps a BDD alive by itself. Two bounded generations give
     recent results a chance to be reused without unbounded cache growth. *)
  module Weak_or = Hashtbl.Make(struct
    type root = int * int64
    type t = root * root
    let equal = (=)
    let hash = Hashtbl.hash
  end)
  let weak_or_current = ref (Weak_or.create 32768)
  let weak_or_previous = ref (Weak_or.create 32768)
  let weak_or_size = ref 0
  let weak_or_limit = 32768
  let root_key = function
    | Leaf bits -> 0,bits
    | Edge (node,negated) -> node.id,(if negated then 1L else 0L)
  let weak_or_key a b =
    let a=root_key a and b=root_key b in
    if Stdlib.compare a b<=0 then a,b else b,a
  let weak_or_find table key =
    match Weak_or.find_opt table key with
    | None -> None
    | Some weak -> Weak.get weak 0
  let weak_or_add key value =
    if !weak_or_size>=weak_or_limit then begin
      weak_or_previous:= !weak_or_current;
      weak_or_current:=Weak_or.create weak_or_limit;
      weak_or_size:=0
    end;
    let weak=Weak.create 1 in
    Weak.set weak 0 (Some value);
    Weak_or.replace !weak_or_current key weak;
    incr weak_or_size
  let weak_or_get a b =
    let key=weak_or_key a b in
    match weak_or_find !weak_or_current key with
    | Some value -> Some value
    | None -> weak_or_find !weak_or_previous key

  let unique=Unique.create 512
  let next_id=ref 0
  let low_variables=Array.make 6 None
  let index variable =
    let idx=Var.index variable in
    if idx<0 then invalid_arg "Table: negative variable index";
    if idx<6 && low_variables.(idx)=None then low_variables.(idx)<-Some variable;
    idx
  let axes=[|0xaaaaaaaaaaaaaaaaL;0xccccccccccccccccL;0xf0f0f0f0f0f0f0f0L;
             0xff00ff00ff00ff00L;0xffff0000ffff0000L;0xffffffff00000000L|]
  let top = function Leaf _ -> 5 | Edge (node,_) -> node.index
  let branches node negated =
    if negated then not' node.high,not' node.low else node.high,node.low

  let make idx variable high low =
    if equals high low then high
    else if idx<6 then match high,low with
      | Leaf a,Leaf b ->
        let axis=axes.(idx) in
        Leaf (Int64.logor (Int64.logand a axis) (Int64.logand b (Int64.lognot axis)))
      | _ -> invalid_arg "Table: incompatible variable order"
    else begin
      let negated=inverted high in
      let high,low=if negated then not' high,not' low else high,low in
      let candidate={id= !next_id+1;index=idx;variable;high;low} in
      let node=Unique.merge unique candidate in
      if node==candidate then incr next_id;
      Edge (node,negated)
    end

  let asserttrue v = let idx=index v in if idx<6 then Leaf axes.(idx) else make idx v t f
  let assertfalse v = not' (asserttrue v)
  let assertvar v value = if value then asserttrue v else assertfalse v

  let[@inline always] memo_pair cache a b compute =
    match a,b with
    | Leaf _,Leaf _ -> compute ()
    | Leaf _,Edge (n,_) | Edge (n,_),Leaf _ when n.index<10 -> compute ()
    | _ ->
      let cache=Lazy.force cache and key=a,b in
      match Binary.find_opt cache key with
      | Some result -> result
      | None -> let result=compute () in Binary.add cache key result;result

  let rec conjunction cache a b =
    match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logand x y)
    | Leaf 0L,_ | _,Leaf 0L -> f
    | Leaf (-1L),other | other,Leaf (-1L) -> other
    | Edge (x,xn),Edge (y,yn) when x==y -> if xn=yn then a else f
    | _ ->
      memo_pair cache a b (fun ()->
        let idx=max (top a) (top b) in
        let variable,ah,al,bh,bl=split idx a b in
        make idx variable (conjunction cache ah bh) (conjunction cache al bl))
  and split idx a b =
    match a,b with
    | Edge (x,xn),Edge (y,yn) when x.index=idx && y.index=idx ->
      let ah,al=branches x xn and bh,bl=branches y yn in x.variable,ah,al,bh,bl
    | Edge (x,xn),_ when x.index=idx ->
      let ah,al=branches x xn in x.variable,ah,al,b,b
    | _,Edge (y,yn) ->
      let bh,bl=branches y yn in y.variable,a,a,bh,bl
    | _ -> assert false

  let (&&&) a b = match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logand x y)
    | _ -> conjunction (lazy (Binary.create 16)) a b
  let union cache a b = match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logor x y)
    | _ -> match weak_or_get a b with
    | Some value -> value
    | None ->
      let value=not' (conjunction cache (not' a) (not' b)) in
      (match value with Edge _ -> weak_or_add (weak_or_key a b) value | Leaf _ -> ());
      value
  let (|||) a b = match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logor x y)
    | _ -> union (lazy (Binary.create 16)) a b
  let fold operation = function
    | [] -> invalid_arg "Table: empty Boolean operation"
    | first::rest -> List.fold_left operation first rest
  let conj = fold (&&&)
  let disj = fold (|||)
  let equal_var a b =
    let x=index a and y=index b in
    if x=y then t
    else
      let idx,variable,other=if x>y then x,a,b else y,b,a in
      let high=asserttrue other in
      make idx variable high (not' high)

  let cofactors idx bits =
    let axis=axes.(idx) and shift=1 lsl idx in
    let high=Int64.logand bits axis and low=Int64.logand bits (Int64.lognot axis) in
    Int64.logor high (Int64.shift_right_logical high shift),
    Int64.logor low (Int64.shift_left low shift)

  let depends idx bits =
    let shift=1 lsl idx in
    let difference=Int64.logxor bits (Int64.shift_left bits shift) in
    Int64.logand difference axes.(idx)<>0L

  let leaf_top bits =
    let rec search idx =
      if idx<0 || depends idx bits then idx else search (idx-1) in
    search 5

  let view = function
    | Leaf 0L -> `Terminal false
    | Leaf (-1L) -> `Terminal true
    | Leaf bits ->
      let idx=leaf_top bits in
      let high,low=cofactors idx bits in
      `Node (Option.get low_variables.(idx),Leaf high,Leaf low)
    | Edge (node,negated) ->
      let high,low=branches node negated in
      `Node (node.variable,high,low)

  let rec fetch get root =
    match root with
    | Leaf 0L -> false
    | Leaf (-1L) -> true
    | Leaf bits ->
      let rec assignment idx selected =
        if idx<0 then selected
        else
          let selected=
            if depends idx bits && get (Option.get low_variables.(idx)) then selected lor (1 lsl idx)
            else selected in
          assignment (idx-1) selected in
      Int64.logand (Int64.shift_right_logical bits (assignment 5 0)) 1L<>0L
    | Edge (node,negated) ->
      let branch=if get node.variable then node.high else node.low in
      fetch get branch <> negated

  (* Use small scalar keys rather than structural equality on the DAG. *)
  module Exact_count=Count_exact.Make(Var)(struct
    type nonrec t=t
    type key=int * int64
    let key = function Leaf bits -> 0,bits | Edge (node,negated) -> 1+2*node.id+Bool.to_int negated,0L
    let view=view
  end)
  let count_exact=Exact_count.count
  let count vars root =
    let positions=Hashtbl.create (List.length vars) in
    let vars=List.sort Var.compare vars in
    List.iteri (fun position var -> Hashtbl.add positions (index var) position) vars;
    let length=List.length vars and cache=Unary.create 128 in
    let scale total bits=if bits>=Sys.int_size then 0 else total lsl bits in
    let rec visit value =
      match Unary.find_opt cache value with
      | Some result -> result
      | None ->
        let result=match view value with
          | `Terminal truth -> length,Bool.to_int truth
          | `Node (var,high,low) ->
            let position=Hashtbl.find positions (index var) in
            let hi,a=visit high and lo,b=visit low in
            position,scale a (hi-position-1)+scale b (lo-position-1) in
        Unary.add cache value result;
        result in
    let position,total=visit root in
    scale total position

  let iter yield vars root =
    let rec loop prefix vars value =
      match view value with
      | `Terminal false -> ()
      | `Terminal true ->
        let rec extend prefix = function
          | [] -> yield prefix
          | v::rest -> extend ((v,true)::prefix) rest; extend ((v,false)::prefix) rest in
        extend prefix vars
      | `Node (v,high,low) ->
        match vars with
        | x::rest when Var.equal x v ->
          loop ((x,true)::prefix) rest high; loop ((x,false)::prefix) rest low
        | x::rest when Var.compare x v<0 ->
          loop ((x,true)::prefix) rest value; loop ((x,false)::prefix) rest value
        | _ -> invalid_arg "Table.iter: missing variable" in
    loop [] (List.sort Var.compare vars) root

  module Nodes=Count_nodes.Make(struct
    type nonrec t=t
    type key=int
    let key = function Leaf _ -> None | Edge (node,_) -> Some node.id
    let children = function Leaf _ -> assert false | Edge (node,_) -> node.high,node.low
  end)
  let count_nodes=Nodes.count_nodes

  type mask={last:int; low:int; selected:int -> bool}
  let empty_mask={last= -1;low=0;selected=(fun _ -> false)}
  let make_mask vars =
    match VarsSet.min_elt_opt vars with
    | None -> empty_mask
    | Some highest ->
      let last=index highest in
      let low=ref 0 in
      if last<6 then begin
        VarsSet.iter (fun v -> low:= !low lor (1 lsl index v)) vars;
        {last;low= !low;selected=(fun _ -> false)}
      end else begin
        let width=Sys.int_size in
        let words=last/width+1 in
        let set_bit idx word=word lor (1 lsl (idx mod width)) in
        let selected=
          if words<=max 16 (VarsSet.cardinal vars) then begin
            let bits=Array.make words 0 in
            VarsSet.iter (fun v -> let i=index v in bits.(i/width)<-set_bit i bits.(i/width);
              if i<6 then low:= !low lor (1 lsl i)) vars;
            fun i -> bits.(i/width) land (1 lsl (i mod width))<>0
          end else begin
            let bits=Hashtbl.create (VarsSet.cardinal vars) in
            VarsSet.iter (fun v ->
              let i=index v in
              let word=Option.value ~default:0 (Hashtbl.find_opt bits (i/width)) in
              Hashtbl.replace bits (i/width) (set_bit i word);
              if i<6 then low:= !low lor (1 lsl i)) vars;
            fun i -> match Hashtbl.find_opt bits (i/width) with
              | None -> false | Some word -> word land (1 lsl (i mod width))<>0
          end in
        {last;low= !low;selected}
      end
  let low_mask vars =
    VarsSet.fold (fun v mask->let i=index v in if i<6 then mask lor (1 lsl i) else mask) vars 0

  let[@inline always] spread bits low shift =
    let open Int64 in
    let merged=logand (logor bits (shift_right_logical bits shift)) low in
    logor merged (shift_left merged shift)

  let quantify_leaf mask bits =
    if mask=0 || bits=0L || bits=(-1L) then bits
    else if mask=63 then -1L
    else
      let bits=if mask land 1<>0 then spread bits 0x5555555555555555L 1 else bits in
      let bits=if mask land 2<>0 then spread bits 0x3333333333333333L 2 else bits in
      let bits=if mask land 4<>0 then spread bits 0x0f0f0f0f0f0f0f0fL 4 else bits in
      let bits=if mask land 8<>0 then spread bits 0x00ff00ff00ff00ffL 8 else bits in
      let bits=if mask land 16<>0 then spread bits 0x0000ffff0000ffffL 16 else bits in
      if mask land 32<>0 then spread bits 0x00000000ffffffffL 32 else bits

  let leaf_moves mask variables =
    VarsMap.fold (fun from into moves->
      let source=index from in
      if moves<0 || source>=6 then moves else
      let target=index into in
      if source=target || mask land (1 lsl source)<>0 then moves
      else if target=(source lxor 1) && mask land (1 lsl target)<>0 then
        moves lor (1 lsl (source land 6))
      else -1) variables 0

  let[@inline always] swap_pair bits low shift =
    let open Int64 in
    let changed=logand (logxor bits (shift_right_logical bits shift)) low in
    logxor bits (logor changed (shift_left changed shift))

  let permute_leaf moves bits =
    let bits=if moves land 1<>0 then swap_pair bits 0x2222222222222222L 1 else bits in
    let bits=if moves land 4<>0 then swap_pair bits 0x00f000f000f000f0L 4 else bits in
    if moves land 16<>0 then swap_pair bits 0x00000000ffff0000L 16 else bits

  exception Rename_order

  let ordered_make v high low =
    let idx=index v in
    if equals high low then high
    else
      let above = function Leaf bits -> idx>=6 || leaf_top bits<idx | Edge (n,_) -> n.index<idx in
      if above high && above low then make idx v high low else raise Rename_order

  let rename variables root =
    let target v=Option.value ~default:v (VarsMap.find_opt v variables) in
    let cache=Unary.create 16 in
    let rec visit value =
      match Unary.find_opt cache value with
      | Some result -> result
      | None ->
        let result=match view value with
          | `Terminal _ -> value
          | `Node (v,high,low) -> ordered_make (target v) (visit high) (visit low) in
        Unary.add cache value result;
        result in
    visit root

  let rename_variables variables root =
    if VarsMap.is_empty variables then root
    else try rename variables root with Rename_order -> invalid_arg "Table: invalid variable renaming"

  let project mask variables a b =
    let mapping=not (VarsMap.is_empty variables) in
    let last_renamed=match VarsMap.min_binding_opt variables with
      | None -> -1 | Some (v,_) -> index v in
    let cache=lazy (Binary.create 32) and boolean=lazy (Binary.create 16)
    and moves=lazy (leaf_moves mask.low variables) in
    let remap_leaf bits =
      if not mapping then Leaf bits else
      let moves=Lazy.force moves in
      if moves>=0 then Leaf (permute_leaf moves bits) else rename variables (Leaf bits) in
    let rec visit a b =
      match a,b with
      | Leaf x,Leaf y -> remap_leaf (quantify_leaf mask.low (Int64.logand x y))
      | Leaf 0L,_ | _,Leaf 0L -> f
      | Edge (x,xn),Edge (y,yn) when x==y && xn<>yn -> f
      | _ ->
        let idx=max (top a) (top b) in
        memo_pair cache a b (fun ()->
          let v,ah,al,bh,bl=split idx a b in
          let high=visit ah bh in
          let selected=idx<=mask.last && mask.selected idx in
          let result=
            if selected then if equals high t then t else union boolean high (visit al bl)
            else
              let low=visit al bl in
              if mapping then
                let target=if idx>last_renamed then v else Option.value ~default:v (VarsMap.find_opt v variables) in
                ordered_make target high low
              else make idx v high low in
          result) in
    visit a b

  let and_exists vars a b =
    if VarsSet.is_empty vars then a &&& b else
    match a,b with
    | Leaf x,Leaf y -> Leaf (quantify_leaf (low_mask vars) (Int64.logand x y))
    | _ -> project (make_mask vars) VarsMap.empty a b
  let and_exists_flip vars map a b =
    if VarsMap.is_empty map then and_exists vars a b
    else match a,b with
    | Leaf x,Leaf y ->
      let mask=low_mask vars in
      let bits=quantify_leaf mask (Int64.logand x y) in
      let moves=leaf_moves mask map in
      if moves>=0 then Leaf (permute_leaf moves bits) else rename_variables map (Leaf bits)
    | _ ->
      let mask=make_mask vars in
      try project mask map a b with Rename_order ->
        rename_variables map (project mask VarsMap.empty a b)
  let remove_variables vars a = and_exists vars a t

  let polarity_flip vars root =
    let mask=make_mask (VarsSet.from_list vars) in
    let cache=Unary.create 16 in
    let rec visit value =
      match Unary.find_opt cache value with
      | Some result -> result
      | None ->
        let result=match value with
          | Leaf bits ->
            let result=ref bits in
            for idx=0 to 5 do
              if mask.low land (1 lsl idx)<>0 then begin
                let axis=axes.(idx) and shift=1 lsl idx in
                result:=Int64.logor
                  (Int64.shift_right_logical (Int64.logand !result axis) shift)
                  (Int64.shift_left (Int64.logand !result (Int64.lognot axis)) shift)
              end
            done;
            Leaf !result
          | Edge (n,negated) ->
            let high,low=branches n negated in
            let h,l=visit high,visit low in
            if n.index<=mask.last && mask.selected n.index then make n.index n.variable l h
            else make n.index n.variable h l in
        Unary.add cache value result; result in
    if mask.last<0 then root else visit root

  let swap_adjacent map root =
    VarsMap.iter (fun from into ->
      match VarsMap.find_opt into map with
      | Some back when Var.equal back from -> ()
      | _ -> invalid_arg "Table.swap_adjacent: non-reciprocal mapping") map;
    let memo=Unary.create 16 and boolean=lazy (Binary.create 16) in
    let rec visit value =
      match Unary.find_opt memo value with
      | Some result -> result
      | None ->
        let result=match view value with
          | `Terminal _ -> value
          | `Node (v,high,low) ->
            let target=match VarsMap.find_opt v map with
              | Some v -> asserttrue v
              | None -> invalid_arg "Table.swap_adjacent: unmapped variable" in
            union boolean (conjunction boolean target (visit high))
              (conjunction boolean (not' target) (visit low)) in
        Unary.add memo value result;result in
    visit root
end

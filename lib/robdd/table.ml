(* One DAG, with a truth table at indices 0..5 and complemented edges above it.
   Independent axes repeat in the table, so leaves need no support metadata. *)
module Make (Var : Intf.IndexedVariable) = struct
  module VarsSet = struct
    include Set.Make(Var)
    let from_list = List.fold_left (fun set v -> add v set) empty
  end
  module VarsMap = struct
    include Map.Make(Var)
    let from_list entries = List.fold_left (fun map (v,x) -> add v x map) empty entries
  end

  type count_token = unit ref
  type node_count = Uncounted | Counted of count_token * int
  type var = Var.t
  type t = Leaf of int64 | Edge of node * bool
  and node = { id:int; index:int; variable:var; high:t; low:t; mutable count:node_count }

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
  type pair = { first:int; second:int; bits:int64; hash:int }

  (* Leaf/leaf calls bypass the caches, so a key needs at most one word of
     truth-table bits. Decision identities encode the edge polarity. *)
  let pair_key a b =
    let id node negated=(node.id lsl 1) lor Bool.to_int negated in
    match a,b with
    | Leaf bits,Edge (node,negated) | Edge (node,negated),Leaf bits ->
      let second=id node negated in
      {first=0;second;bits;hash=Hashtbl.hash bits*65599+second}
    | Edge (a,an),Edge (b,bn) ->
      let a=id a an and b=id b bn in
      let first=min a b and second=max a b in
      {first;second;bits=0L;hash=first*65599+second}
    | Leaf _,Leaf _ -> assert false

  let same_pair a b=a.first=b.first && a.second=b.second && a.bits=b.bits
  module Binary = Hashtbl.Make(struct type t=pair let equal=same_pair let hash pair=pair.hash end)

  type counters = {
    mutable local_hits:int; mutable current_hits:int; mutable previous_hits:int;
    mutable misses:int; mutable admissions:int; mutable promotions:int;
    mutable rotations:int; mutable memo_rotations:int; mutable max_memo_entries:int;
    mutable memory_checks:int; mutable major_collections:int;
  }

  let counters () = {
    local_hits=0;current_hits=0;previous_hits=0;misses=0;admissions=0;
    promotions=0;rotations=0;memo_rotations=0;max_memo_entries=0;
    memory_checks=0;major_collections=0;
  }

  let or_stats=counters ()
  let generation_limit=32768
  let memo_limit=500000

  (* Each operation owns its strong memos, including the Boolean work done
     during projection. Release all of them together at the entry limit. *)
  type operation = {
    stats:counters;
    mutable entries:int;
    mutable countdown:int;
    mutable clear:(unit -> unit) list;
    mutable admit:(unit -> unit) list;
  }

  let flush operation =
    List.iter (fun admit -> admit ()) (List.rev operation.admit);
    operation.admit<-[]

  let release operation =
    flush operation;
    List.iter (fun clear -> clear ()) operation.clear;
    operation.entries<-0

  let rotate_memos operation =
    if operation.entries>0 then begin
      operation.stats.memo_rotations<-operation.stats.memo_rotations+1;
      release operation
    end

  let reserve operation =
    if operation.entries=memo_limit then rotate_memos operation;
    operation.entries<-operation.entries+1;
    if operation.entries>operation.stats.max_memo_entries then
      operation.stats.max_memo_entries<-operation.entries

  let memo operation create reset =
    lazy (let table=create () in
      operation.clear<-(fun () -> reset table)::operation.clear;
      table)

  type budget = {
    check:unit -> unit;
    on_sample:unit -> unit;
    bytes:int;
    mutable next_sample:float;
    mutable checks:int;
    mutable collections:int;
    mutable gc_seconds:float;
    mutable peak_heap_bytes:int;
    mutable peak_live_bytes:int;
  }

  let runtime=ref None
  let last_budget=ref None
  let operation_check=ref ignore

  let with_operation_check ~check run =
    let previous= !operation_check in
    Fun.protect ~finally:(fun()->operation_check:=previous)(fun()->
      operation_check:=check;
      run ())

  let check_budget budget operation =
    budget.check ();
    let now=Unix.gettimeofday () in
    if now>=budget.next_sample then begin
      budget.next_sample<-now+.1.;
      budget.checks<-budget.checks+1;
      Option.iter (fun op -> op.stats.memory_checks<-op.stats.memory_checks+1) operation;
      let bytes words=words*(Sys.word_size/8) in
      let heap=bytes (Gc.quick_stat ()).heap_words in
      budget.peak_heap_bytes<-max budget.peak_heap_bytes heap;
      let threshold fraction=(budget.bytes/100)*fraction+(budget.bytes mod 100)*fraction/100 in
      if heap>=threshold 65 then begin
        Option.iter rotate_memos operation;
        let started=Unix.gettimeofday () in
        Gc.full_major ();
        let live=bytes (Gc.stat ()).live_words in
        let finished=Unix.gettimeofday () in
        budget.next_sample<-finished+.1.;
        budget.peak_live_bytes<-max budget.peak_live_bytes live;
        budget.collections<-budget.collections+1;
        Option.iter (fun op -> op.stats.major_collections<-op.stats.major_collections+1) operation;
        budget.gc_seconds<-budget.gc_seconds+.(finished-.started);
        if live>threshold 85 then raise Out_of_memory;
        budget.check ()
      end;
      budget.on_sample ()
    end

  let checkpoint () =
    match !runtime with None -> () | Some budget -> check_budget budget None

  let tick operation =
    operation.countdown<-operation.countdown-1;
    if operation.countdown=0 then begin
      operation.countdown<-1024;
      !operation_check ();
      match !runtime with
      | None -> ()
      | Some budget -> check_budget budget (Some operation)
    end

  let with_budget ?(on_sample=ignore) ~memory ~check run =
    if memory<=0 then invalid_arg "Table: nonpositive memory budget";
    let saved= !runtime and control=Gc.get () in
    let words=memory/(Sys.word_size/8) in
    let budget={check;on_sample;bytes=memory;next_sample=0.;checks=0;collections=0;gc_seconds=0.;
      peak_heap_bytes=0;peak_live_bytes=0} in
    Fun.protect ~finally:(fun () ->
      runtime:=saved;
      last_budget:=Some {budget with check=ignore;on_sample=ignore};
      Gc.set control) (fun () ->
      runtime:=Some budget;
      Gc.set {control with minor_heap_size=min (8*1024*1024/(Sys.word_size/8))
        (max control.minor_heap_size (words/4096));major_heap_increment=8*1024*1024;
        space_overhead=60;max_overhead=100};
      checkpoint ();
      run ())

  let run_operation stats run =
    let operation={stats;entries=0;countdown=1024;clear=[];admit=[]} in
    let result=run operation in
    flush operation;
    result

  let traversal_check () =
    match !runtime with
    | None -> ignore
    | Some budget ->
      let remaining=ref 1024 in
      fun () ->
        decr remaining;
        if !remaining=0 then begin
          remaining:=1024;
          !operation_check ();
          check_budget budget None
        end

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
  let weak_or_limit = generation_limit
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
      weak_or_size:=0;
      or_stats.rotations<-or_stats.rotations+1
    end;
    let weak=Weak.create 1 in
    Weak.set weak 0 (Some value);
    Weak_or.replace !weak_or_current key weak;
    incr weak_or_size
  let weak_or_get a b =
    let key=weak_or_key a b in
    match weak_or_find !weak_or_current key with
    | Some _ as hit -> or_stats.current_hits<-or_stats.current_hits+1;hit
    | None ->
      match weak_or_find !weak_or_previous key with
      | Some _ as hit -> or_stats.previous_hits<-or_stats.previous_hits+1;hit
      | None -> or_stats.misses<-or_stats.misses+1;None

  (* Numeric contexts are shared by keys from different invocations. The
     interner itself only keeps them weakly. *)
  type context = { quantified:int list; renamed:(int*int) list; hash:int }
  module Contexts=Weak.Make(struct
    type t=context
    let equal a b=a.quantified=b.quantified && a.renamed=b.renamed
    let hash c=c.hash
  end)
  let contexts=Contexts.create 16
  let context quantified renamed =
    let hash=List.fold_left (fun h i -> h*65599+i) 0 quantified in
    let hash=List.fold_left (fun h (from,target) -> (h*65599+from)*65599+target) hash renamed in
    Contexts.merge contexts {quantified;renamed;hash}
  let no_context=context [] []

  module Persistent=Hashtbl.Make(struct
    type t=context * pair
    let equal (p,a) (q,b)=p==q && same_pair a b
    let hash (context,(pair:pair))=context.hash*65599+pair.hash
  end)
  type weak_result = Weak_node of node Weak.t * bool | Weak_leaf of t Weak.t
  type generation = {
    values:weak_result Persistent.t;
    (* A negative test avoids hashing the context and looking up an absent
       pair. Bits are reset when the generation is recycled. *)
    filter:Bytes.t;
  }
  let filter_bits=1 lsl 18
  let generation ()={values=Persistent.create 16;filter=Bytes.make (filter_bits/8) '\000'}
  let filter_index hash=(hash lxor (hash lsr 16)) land (filter_bits-1)
  let contains generation i =
    Char.code (Bytes.unsafe_get generation.filter (i lsr 3)) land (1 lsl (i land 7))<>0
  let register generation i =
    let byte=i lsr 3 in
    let bits=Char.code (Bytes.unsafe_get generation.filter byte) lor (1 lsl (i land 7)) in
    Bytes.unsafe_set generation.filter byte (Char.chr bits)

  type cache = {
    stats:counters;
    mutable current:generation;
    mutable previous:generation;
  }
  let cache ()={stats=counters ();current=generation ();previous=generation ()}
  let and_cache=cache () and exists_cache=cache () and flip_cache=cache ()

  let weak_result value =
    match value with
    | Leaf _ ->
      let weak=Weak.create 1 in Weak.set weak 0 (Some value);Weak_leaf weak
    | Edge (node,negated) ->
      let weak=Weak.create 1 in Weak.set weak 0 (Some node);Weak_node (weak,negated)

  let cached_result = function
    | Weak_leaf weak -> Weak.get weak 0
    | Weak_node (weak,negated) ->
      match Weak.get weak 0 with None -> None | Some node -> Some (Edge (node,negated))

  let store cache ((_,pair) as key) weak =
    if Persistent.length cache.current.values=generation_limit
       && not (Persistent.mem cache.current.values key) then begin
      let reusable=cache.previous in
      Persistent.clear reusable.values;
      Bytes.fill reusable.filter 0 (Bytes.length reusable.filter) '\000';
      cache.previous<-cache.current;
      cache.current<-reusable;
      cache.stats.rotations<-cache.stats.rotations+1
    end;
    register cache.current (filter_index pair.hash);
    Persistent.replace cache.current.values key weak

  let lookup cache context (pair:pair) =
    let i=filter_index pair.hash in
    let current=contains cache.current i and previous=contains cache.previous i in
    if not (current || previous) then begin
      cache.stats.misses<-cache.stats.misses+1;
      None
    end else
      let key=Lazy.force context,pair in
      let find possible generation =
        if not possible then None else
        let table=generation.values in
        match Persistent.find_opt table key with
        | None -> None
        | Some weak ->
          match cached_result weak with
          | None -> Persistent.remove table key;None
          | Some result -> Some (weak,result) in
      match find current cache.current with
      | Some (_,result) -> cache.stats.current_hits<-cache.stats.current_hits+1;Some result
      | None ->
        match find previous cache.previous with
        | Some (weak,result) ->
          cache.stats.previous_hits<-cache.stats.previous_hits+1;
          cache.stats.promotions<-cache.stats.promotions+1;
          Persistent.remove cache.previous.values key;
          store cache key weak;
          Some result
        | None -> cache.stats.misses<-cache.stats.misses+1;None

  let statistics () =
    let fields stats current previous =
      ["local_hits",stats.local_hits;"current_hits",stats.current_hits;
       "previous_hits",stats.previous_hits;"misses",stats.misses;
       "admissions",stats.admissions;"promotions",stats.promotions;
       "rotations",stats.rotations;"memo_rotations",stats.memo_rotations;
       "max_memo_entries",stats.max_memo_entries;"memory_checks",stats.memory_checks;
       "major_collections",stats.major_collections;
       "current_entries",current;"previous_entries",previous] in
    let persistent name cache =
      name,fields cache.stats (Persistent.length cache.current.values) (Persistent.length cache.previous.values) in
    ["or",fields or_stats (Weak_or.length !weak_or_current) (Weak_or.length !weak_or_previous);
     persistent "and" and_cache;persistent "and_exists" exists_cache;
     persistent "and_exists_flip" flip_cache]

  let next_id=ref 0

  let memory_statistics () =
    match !runtime, !last_budget with
    | None,None -> []
    | Some budget,_ | None,Some budget ->
      ["budget_bytes",budget.bytes;"checks",budget.checks;"major_collections",budget.collections;
       "gc_microseconds",int_of_float (budget.gc_seconds*.1e6);
       "peak_heap_bytes",budget.peak_heap_bytes;"peak_live_after_gc_bytes",budget.peak_live_bytes;
       "decision_nodes_created",!next_id]

  let unique=Unique.create 512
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
      let candidate={id= !next_id+1;index=idx;variable;high;low;count=Uncounted} in
      let node=Unique.merge unique candidate in
      if node==candidate then incr next_id;
      Edge (node,negated)
    end

  let asserttrue v = let idx=index v in if idx<6 then Leaf axes.(idx) else make idx v t f
  let assertfalse v = not' (asserttrue v)
  let assertvar v value = if value then asserttrue v else assertfalse v

  type entry = { result:t; mutable reused:bool }
  type binary_memo = {
    persistent:cache;
    context:context Lazy.t;
    local:entry Binary.t Lazy.t;
  }

  let binary_memo operation persistent context capacity =
    lazy {persistent;context;local=memo operation (fun () -> Binary.create capacity) Binary.reset}

  let[@inline always] memo_pair operation get_memo a b compute =
    tick operation;
    match a,b with
    | Leaf _,Leaf _ -> compute ()
    | Leaf _,Edge (n,_) | Edge (n,_),Leaf _ when n.index<10 -> compute ()
    | _ ->
      let memo=Lazy.force get_memo in
      let table=Lazy.force memo.local and pair=pair_key a b in
      let persistent=memo.persistent in
      match Binary.find_opt table pair with
      | Some entry ->
        persistent.stats.local_hits<-persistent.stats.local_hits+1;
        if not entry.reused then begin
          entry.reused<-true;
          let key=Lazy.force memo.context,pair in
          operation.admit<-(fun () ->
            persistent.stats.admissions<-persistent.stats.admissions+1;
            store persistent key (weak_result entry.result))::operation.admit
        end;
        entry.result
      | None ->
        match lookup persistent memo.context pair with
        | Some result -> result
        | None ->
          let result=compute () in
          reserve operation;
          Binary.add table pair {result;reused=false};
          result

  let rec conjunction operation cache a b =
    match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logand x y)
    | Leaf 0L,_ | _,Leaf 0L -> f
    | Leaf (-1L),other | other,Leaf (-1L) -> other
    | Edge (x,xn),Edge (y,yn) when x==y -> if xn=yn then a else f
    | _ ->
      memo_pair operation cache a b (fun ()->
        let idx=max (top a) (top b) in
        let variable,ah,al,bh,bl=split idx a b in
        make idx variable (conjunction operation cache ah bh) (conjunction operation cache al bl))
  and split idx a b =
    match a,b with
    | Edge (x,xn),Edge (y,yn) when x.index=idx && y.index=idx ->
      let ah,al=branches x xn and bh,bl=branches y yn in x.variable,ah,al,bh,bl
    | Edge (x,xn),_ when x.index=idx ->
      let ah,al=branches x xn in x.variable,ah,al,b,b
    | _,Edge (y,yn) ->
      let bh,bl=branches y yn in y.variable,a,a,bh,bl
    | _ -> assert false

  let boolean operation = binary_memo operation and_cache (lazy no_context) 16

  let (&&&) a b = match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logand x y)
    | Leaf 0L,_ | _,Leaf 0L -> f
    | Leaf (-1L),other | other,Leaf (-1L) -> other
    | Edge (x,xn),Edge (y,yn) when x==y -> if xn=yn then a else f
    | _ -> run_operation and_cache.stats (fun operation ->
      conjunction operation (boolean operation) a b)
  let union operation cache a b = match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logor x y)
    | _ -> match weak_or_get a b with
    | Some value -> value
    | None ->
      let value=not' (conjunction operation cache (not' a) (not' b)) in
      (match value with Edge _ -> weak_or_add (weak_or_key a b) value | Leaf _ -> ());
      value
  let (|||) a b = match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logor x y)
    | _ -> run_operation or_stats (fun operation -> union operation (boolean operation) a b)
  let fold operation = function
    | [] -> invalid_arg "Table: empty Boolean operation"
    | first::rest ->
      let check=traversal_check () in
      List.fold_left (fun acc value -> check ();operation acc value) first rest
  let conj = function
    | [] -> invalid_arg "Table: empty Boolean operation"
    | [value] -> value
    | [left;right] -> left &&& right
    | values ->
      run_operation and_cache.stats (fun operation ->
        let rec collect bits nodes = function
          | [] ->
            let nodes=if bits=(-1L) then nodes else Leaf bits::nodes in
            let operands=Array.of_list nodes in
            let by_root a b=Int.compare (top b) (top a) in
            (match !runtime with
             | None -> Array.sort by_root operands
             | Some _ -> Array.sort (fun a b->tick operation;by_root a b) operands);
            let cache=boolean operation in
            let rec reduce first past =
              tick operation;
              if past-first=1 then operands.(first)
              else
                let middle=first+(past-first)/2 in
                match reduce first middle with
                | Leaf 0L -> f
                | left -> conjunction operation cache left (reduce middle past) in
            if Array.length operands=0 then t else reduce 0 (Array.length operands)
          | Leaf leaf::rest ->
            tick operation;
            let bits=Int64.logand bits leaf in
            if bits=0L then f else collect bits nodes rest
          | (Edge _ as node)::rest ->
            tick operation;
            collect bits (node::nodes) rest in
        collect (-1L) [] values)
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

  let fetch get root =
    let check=traversal_check () in
    let rec visit root =
      check ();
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
        visit branch <> negated
    in visit root

  (* Use small scalar keys rather than structural equality on the DAG. *)
  module Exact_count=Count_exact.Make(Var)(struct
    type nonrec t=t
    type key=int * int64
    let key = function Leaf bits -> 0,bits | Edge (node,negated) -> 1+2*node.id+Bool.to_int negated,0L
    let view=view
  end)
  let count_exact vars root =
    Exact_count.count_with_limits ~check:(traversal_check ()) ~max_entries:memo_limit vars root

  (* A compact leaf describes all 64 assignments of the lowest six axes. *)
  let population =
    Array.init 256 (fun byte ->
      let rec loop n sum = if n=0 then sum else loop (n land (n-1)) (sum+1) in
      loop byte 0)

  let leaf_population bits =
    let rec loop bytes bits sum =
      if bytes=0 then sum
      else loop (bytes-1) (Int64.shift_right_logical bits 8)
          (sum+population.(Int64.to_int bits land 255)) in
    loop 8 bits 0

  (* One scalar per live node, tagged with the ordered variable universe.
     The token does not retain any nodes or variable values. *)
  let last_count_universe=ref ([],ref ())
  let count_token indices =
    let previous,token= !last_count_universe in
    if previous=indices then token
    else begin
      let token=ref () in
      last_count_universe:=(indices,token);
      token
    end

  let count_stats=counters ()
  let count vars root = run_operation count_stats (fun operation ->
    let indices=List.map index (List.sort Var.compare vars) in
    let length=List.length indices in
    let positions=Hashtbl.create length and low_mask=ref 0 in
    List.iteri (fun position i ->
      Hashtbl.replace positions i position;
      if i<6 then low_mask:= !low_mask lor (1 lsl i)) indices;
    let missing=63 lxor !low_mask in
    let omitted=population.(missing) in
    let token=count_token indices in
    let scale total bits=if bits>=Sys.int_size then 0 else total lsl bits in
    let rec visit value =
      tick operation;
      match value with
      | Leaf bits ->
        if missing<>0 then
          for i=0 to 5 do
            if missing land (1 lsl i)<>0 && depends i bits then raise Not_found
          done;
        length-(6-omitted),leaf_population bits lsr omitted
      | Edge (node,negative) ->
        let position=Hashtbl.find positions node.index in
        let total=match node.count with
          | Counted (previous,n) when previous==token -> n
          | _ ->
            let hi,a=visit node.high and lo,b=visit node.low in
            let n=scale a (hi-position-1)+scale b (lo-position-1) in
            node.count<-Counted (token,n);
            n in
        position,(if negative then scale 1 (length-position)-total else total) in
    let position,total=visit root in
    scale total position)

  let iter yield vars root =
    let check=traversal_check () in
    let rec loop prefix vars value =
      check ();
      match view value with
      | `Terminal false -> ()
      | `Terminal true ->
        let rec extend prefix = function
          | [] -> check (); yield prefix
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

  (* Interned identities can be sparse after collection. Allocate bitmap
     pages only for the identities visited by this call. *)
  let count_nodes root =
    let check=traversal_check () in
    let pages=Hashtbl.create 32 and recent=Array.make 32 None in
    let word_shift=if Sys.int_size>32 then 5 else 4 in
    let word_mask=(1 lsl word_shift)-1 in
    let claim id =
      let number=id lsr 10 in
      let offset=id land 1023 in
      let slot=number land 31 in
      let page=match recent.(slot) with
        | Some (previous,page) when previous=number -> page
        | _ ->
          let page=match Hashtbl.find_opt pages number with
            | Some page -> page
            | None ->
              let page=Array.make (1024 lsr word_shift) 0 in
              Hashtbl.add pages number page;
              page in
          recent.(slot)<-Some (number,page);
          page in
      let word=offset lsr word_shift and bit=1 lsl (offset land word_mask) in
      let before=page.(word) in
      if before land bit<>0 then false
      else begin page.(word)<-before lor bit;true end in
    let rec visit total value rest =
      check ();
      match value with
      | Edge (node,_) when claim node.id ->
        visit (total+1) node.high (node.low::rest)
      | _ ->
        match rest with
        | [] -> total
        | next::rest -> visit total next rest in
    visit 0 root []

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

  let rename operation variables =
    let target v=Option.value ~default:v (VarsMap.find_opt v variables) in
    let cache=memo operation (fun () -> Unary.create 16) Unary.reset in
    let rec visit value =
      tick operation;
      let cache=Lazy.force cache in
      match Unary.find_opt cache value with
      | Some result -> result
      | None ->
        let result=match view value with
          | `Terminal _ -> value
          | `Node (v,high,low) -> ordered_make (target v) (visit high) (visit low) in
        reserve operation;
        Unary.replace cache value result;
        result in
    visit

  let rename_checked operation variables root =
    try rename operation variables root with Rename_order -> invalid_arg "Table: invalid variable renaming"

  let rename_stats=counters ()
  let rename_variables variables root =
    if VarsMap.is_empty variables then root
    else run_operation rename_stats (fun operation -> rename_checked operation variables root)

  let project operation persistent quantified mask variables a b =
    let mapping=not (VarsMap.is_empty variables) in
    let last_renamed=match VarsMap.min_binding_opt variables with
      | None -> -1 | Some (v,_) -> index v in
    let parameters=lazy (context
      (List.map index (VarsSet.elements quantified))
      (List.map (fun (from,target) -> index from,index target) (VarsMap.bindings variables))) in
    let cache=binary_memo operation persistent parameters 32 and boolean=boolean operation
    and moves=lazy (leaf_moves mask.low variables)
    and rename_leaf=lazy (rename operation variables) in
    let remap_leaf bits =
      if not mapping then Leaf bits else
      let moves=Lazy.force moves in
      if moves>=0 then Leaf (permute_leaf moves bits) else (Lazy.force rename_leaf) (Leaf bits) in
    let rec visit a b =
      match a,b with
      | Leaf x,Leaf y -> remap_leaf (quantify_leaf mask.low (Int64.logand x y))
      | Leaf 0L,_ | _,Leaf 0L -> f
      | Edge (x,xn),Edge (y,yn) when x==y && xn<>yn -> f
      | _ ->
        memo_pair operation cache a b (fun ()->
          let idx=max (top a) (top b) in
          let v,ah,al,bh,bl=split idx a b in
          let high=visit ah bh in
          let selected=idx<=mask.last && mask.selected idx in
          let result=
            if selected then if equals high t then t else union operation boolean high (visit al bl)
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
    | _ -> run_operation exists_cache.stats (fun operation ->
      project operation exists_cache vars (make_mask vars) VarsMap.empty a b)
  let and_exists_flip vars map a b =
    if VarsMap.is_empty map then and_exists vars a b
    else match a,b with
    | Leaf x,Leaf y ->
      let mask=low_mask vars in
      let bits=quantify_leaf mask (Int64.logand x y) in
      let moves=leaf_moves mask map in
      if moves>=0 then Leaf (permute_leaf moves bits) else rename_variables map (Leaf bits)
    | _ ->
      run_operation flip_cache.stats (fun operation ->
        let mask=make_mask vars in
        try project operation flip_cache vars mask map a b with Rename_order ->
          release operation;
          rename_checked operation map (project operation exists_cache vars mask VarsMap.empty a b))
  let remove_variables vars a = and_exists vars a t

  let polarity_stats=counters ()
  let polarity_flip vars root = run_operation polarity_stats (fun operation ->
    let mask=make_mask (VarsSet.from_list vars) in
    let cache=memo operation (fun () -> Unary.create 16) Unary.reset in
    let rec visit value =
      tick operation;
      let cache=Lazy.force cache in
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
        reserve operation;
        Unary.replace cache value result; result in
    if mask.last<0 then root else visit root)

  let swap_stats=counters ()
  let swap_adjacent map root = run_operation swap_stats (fun operation ->
    VarsMap.iter (fun from into ->
      match VarsMap.find_opt into map with
      | Some back when Var.equal back from -> ()
      | _ -> invalid_arg "Table.swap_adjacent: non-reciprocal mapping") map;
    let memo=memo operation (fun () -> Unary.create 16) Unary.reset and boolean=boolean operation in
    let rec visit value =
      tick operation;
      let memo=Lazy.force memo in
      match Unary.find_opt memo value with
      | Some result -> result
      | None ->
        let result=match view value with
          | `Terminal _ -> value
          | `Node (v,high,low) ->
            let target=match VarsMap.find_opt v map with
              | Some v -> asserttrue v
              | None -> invalid_arg "Table.swap_adjacent: unmapped variable" in
            union operation boolean (conjunction operation boolean target (visit high))
              (conjunction operation boolean (not' target) (visit low)) in
        reserve operation;
        Unary.replace memo value result;result in
    visit root)
end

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
  module Ternary = Hashtbl.Make(struct
    type nonrec t=t*t*t
    let equal (a,b,c) (x,y,z)=equals a x && equals b y && equals c z
    let hash (a,b,c)=(hash a*65599+hash b)*65599+hash c
  end)

  type counters = {
    mutable local_hits:int; mutable current_hits:int; mutable previous_hits:int;
    mutable misses:int; mutable admissions:int; mutable promotions:int;
    mutable rotations:int; mutable memo_rotations:int; mutable max_memo_entries:int;
    mutable memory_checks:int; mutable major_collections:int;
    mutable calls:int; mutable seconds:float;
    mutable memo_growths:int; mutable suffix_reuses:int; mutable suffix_conjunctions:int;
    mutable fallbacks:int; mutable batch_calls:int; mutable batch_sources:int;
  }

  let counters () = {
    local_hits=0;current_hits=0;previous_hits=0;misses=0;admissions=0;
    promotions=0;rotations=0;memo_rotations=0;max_memo_entries=0;
    memory_checks=0;major_collections=0;calls=0;seconds=0.;
    memo_growths=0;suffix_reuses=0;suffix_conjunctions=0;fallbacks=0;batch_calls=0;batch_sources=0;
  }

  let or_stats=counters ()
  let count_stats=counters ()
  let exact_count_stats=counters ()
  let node_count_stats=counters ()
  let iter_stats=counters ()
  let suffix_stats=counters ()
  let fixed_insert_stats=counters ()
  let fresh_assign_stats=counters ()
  let rename_stats=counters ()
  let polarity_stats=counters ()
  let swap_stats=counters ()
  let intersects_stats=counters ()
  let active_operation=ref None
  let generation_limit=32768
  let memo_limit=500000
  let intersection_current=ref (Binary.create generation_limit)
  let intersection_previous=ref (Binary.create generation_limit)

  (* Each operation owns its strong memos, including the Boolean work done
     during projection. Release all of them together at the entry limit. *)
  type operation = {
    stats:counters;
    mutable entries:int;
    mutable entry_limit:int;
    adaptive_memo:bool;
    recoverable:bool;
    mutable memo_hits:int;
    mutable initial_growth:bool;
    mutable countdown:int;
    mutable work_left:int option;
    mutable clear:(unit -> unit) list;
    mutable admit:(unit -> unit) list;
    mutable admit_count:int;
  }

  let flush operation =
    List.iter (fun admit -> admit ()) (List.rev operation.admit);
    operation.admit<-[];
    operation.admit_count<-0

  let admit operation publish =
    operation.admit<-publish::operation.admit;
    operation.admit_count<-operation.admit_count+1;
    (* Keep the pending weak-cache publications bounded even when the
       strong projection memo has grown far beyond one generation. *)
    if operation.adaptive_memo && operation.admit_count>=generation_limit then flush operation

  let release operation =
    flush operation;
    List.iter (fun clear -> clear ()) operation.clear;
    operation.entries<-0;
    operation.memo_hits<-0

  let rotate_memos operation =
    if operation.entries>0 then begin
      operation.stats.memo_rotations<-operation.stats.memo_rotations+1;
      release operation
    end

  let memo operation create reset =
    lazy (let table=create () in
      operation.clear<-(fun () -> reset table)::operation.clear;
      table)

  type budget = {
    check:unit -> unit;
    on_sample:unit -> unit;
    memory_used:unit -> int;
    bytes:int;
    mutable next_sample:float;
    mutable checks:int;
    mutable collections:int;
    mutable gc_seconds:float;
    mutable peak_heap_bytes:int;
    mutable peak_live_bytes:int;
    mutable sampled_major_words:float;
    mutable sampled_major_collections:int;
    mutable live_sample:(int * float) option;
    mutable last_forced_words:float option;
    mutable last_forced_heap:int option;
    mutable estimated_live_bytes:int;
    mutable pressure_skips:int;
    mutable gc_started:float option;
    mutable resident_bytes:int;
    mutable peak_resident_bytes:int;
    mutable projection_retries:int;
    mutable compactions:int;
  }

  let runtime=ref None
  let last_budget=ref None
  let operation_check=ref ignore

  let word_bytes words=words*(Sys.word_size/8)

  let allocated_bytes words =
    let bytes=max 0. words*.float_of_int(Sys.word_size/8) in
    if bytes>=float_of_int max_int then max_int else int_of_float bytes

  let threshold budget fraction =
    (budget.bytes/100)*fraction+(budget.bytes mod 100)*fraction/100

  (* quick_stat reports live words from a completed major cycle, while
     major_words can include more recent allocations. Use the previous
     sample's allocation counter as a conservative starting point for the
     new live estimate. The reserved heap alone overstates memory pressure
     when OCaml can reuse free space. *)
  let sample_memory budget =
    let stat=Gc.quick_stat () in
    let heap=word_bytes stat.heap_words in
    if stat.major_collections>budget.sampled_major_collections then
      budget.live_sample<-Some(word_bytes stat.live_words,budget.sampled_major_words);
    budget.sampled_major_words<-stat.major_words;
    budget.sampled_major_collections<-stat.major_collections;
    let live=match budget.live_sample with
      | None->heap
      | Some(live,baseline)->
        let increase=allocated_bytes (stat.major_words-.baseline) in
        if increase>=max 0 (heap-live) then heap else live+increase in
    budget.estimated_live_bytes<-live;
    budget.peak_heap_bytes<-max budget.peak_heap_bytes heap;
    heap,stat.major_words

  let sample_resident budget =
    let memory=budget.memory_used () in
    budget.resident_bytes<-memory;
    budget.peak_resident_bytes<-max budget.peak_resident_bytes memory;
    memory

  (* A large cache only earns more capacity if it actually reuses work.
     Low-reuse traversals can use the first growth step but must release
     obsolete intermediate nodes before accumulating millions of them. *)
  let reserve operation =
    if operation.entries>=operation.entry_limit then begin
      (* Increase unbounded operation memos while retaining headroom for
         result nodes, pending admissions and the rest of the solver. *)
      let grown=match !runtime with
        | Some budget when operation.adaptive_memo &&
            (not operation.initial_growth || operation.memo_hits>=operation.entries/32)->
          ignore(sample_memory budget);
          let resident=sample_resident budget in
          let headroom=max 0 (min (threshold budget 55-budget.estimated_live_bytes)
            (threshold budget 80-resident)) in
          let extra=min operation.entry_limit (headroom/256) in
          if extra>=operation.entry_limit/4 then begin
            operation.entry_limit<-operation.entry_limit+extra;
            operation.initial_growth<-true;
            operation.stats.memo_growths<-operation.stats.memo_growths+1;
            true
          end else false
        | _->false in
      if not grown then begin
        rotate_memos operation;
        if operation.adaptive_memo then operation.entry_limit<-max memo_limit (operation.entry_limit/2)
      end
    end;
    operation.entries<-operation.entries+1;
    if operation.entries>operation.stats.max_memo_entries then
      operation.stats.max_memo_entries<-operation.entries

  let with_operation_check ~check run =
    let previous= !operation_check in
    Fun.protect ~finally:(fun()->operation_check:=previous)(fun()->
      operation_check:=check;
      run ())

  exception Projection_pressure

  let collect_budget ?(compact=false) budget operation =
    Option.iter(fun op->
      rotate_memos op;
      op.entry_limit<-memo_limit)operation;
    let started=Unix.gettimeofday () in
    budget.gc_started<-Some started;
    let stat=Fun.protect ~finally:(fun()->
      budget.gc_started<-None;
      budget.gc_seconds<-budget.gc_seconds+.(Unix.gettimeofday()-.started)) (fun()->
      budget.on_sample ();
      (* Gc.stat already performs a full major collection. After
         unwinding a failed projection, compaction can release fragmented
         heap pages before trying the lower-memory implementation. *)
      if compact then begin
        Gc.compact ();
        budget.compactions<-budget.compactions+1;
        Gc.quick_stat ()
      end else Gc.stat ()) in
    let live=word_bytes stat.live_words in
    let finished=Unix.gettimeofday () in
    budget.next_sample<-finished+.0.05;
    budget.live_sample<-Some(live,stat.major_words);
    budget.sampled_major_words<-stat.major_words;
    budget.sampled_major_collections<-stat.major_collections;
    budget.last_forced_words<-Some stat.major_words;
    budget.last_forced_heap<-Some(word_bytes stat.heap_words);
    budget.estimated_live_bytes<-live;
    budget.peak_live_bytes<-max budget.peak_live_bytes live;
    budget.collections<-budget.collections+1;
    Option.iter (fun op -> op.stats.major_collections<-op.stats.major_collections+1) operation;
    let resident=sample_resident budget in
    budget.on_sample ();
    if live>threshold budget 85 || resident>=threshold budget 92 then raise Out_of_memory;
    budget.check ()

  let check_budget budget operation =
    budget.check ();
    let now=Unix.gettimeofday () in
    if now>=budget.next_sample then begin
      budget.checks<-budget.checks+1;
      Option.iter (fun op -> op.stats.memory_checks<-op.stats.memory_checks+1) operation;
      let heap,major_words=sample_memory budget in
      let resident=sample_resident budget in
      let near_limit=max heap resident>=threshold budget 75 in
      budget.next_sample<-now+.(if near_limit then 0.05 else 0.2);
      let growth=Option.fold ~none:max_int
        ~some:(fun previous->allocated_bytes (major_words-.previous))budget.last_forced_words in
      let pressure=heap>=threshold budget 65 in
      let heap_growth=Option.fold ~none:max_int
        ~some:(fun previous->max 0 (heap-previous))budget.last_forced_heap in
      let recoverable=Option.fold ~none:false ~some:(fun op->op.recoverable)operation in
      (* Unwind the temporary recursive results before collecting when a
         fused projection is approaching the process limit. *)
      if recoverable && (resident>=threshold budget 80 ||
          budget.estimated_live_bytes>=threshold budget 80) then begin
        budget.projection_retries<-budget.projection_retries+1;
        budget.on_sample ();
        raise Projection_pressure
      end;
      let collect=resident>=threshold budget 90 ||
        (pressure && (budget.live_sample=None ||
          budget.estimated_live_bytes>threshold budget 85 ||
          (budget.estimated_live_bytes>=threshold budget 75 && growth>=threshold budget 3) ||
          (heap>=threshold budget 95 && heap_growth>=threshold budget 1))) in
      if collect then collect_budget budget operation
      else if pressure then budget.pressure_skips<-budget.pressure_skips+1;
      budget.on_sample ()
    end

  let checkpoint () =
    match !runtime with None -> () | Some budget -> check_budget budget None

  exception Work_limit

  let tick operation =
    operation.countdown<-operation.countdown-1;
    if operation.countdown=0 then begin
      !operation_check ();
      (match operation.work_left with
       | None -> operation.countdown<-1024
       | Some remaining ->
         if remaining<=1024 then raise Work_limit;
         let next=remaining-1024 in
         operation.work_left<-Some next;
         operation.countdown<-min 1024 next);
      match !runtime with
      | None -> ()
      | Some budget -> check_budget budget (Some operation)
    end

  let with_budget ?(on_sample=ignore) ?(memory_used=fun()->0) ~memory ~check run =
    if memory<=0 then invalid_arg "Table: nonpositive memory budget";
    let saved= !runtime and control=Gc.get () in
    let words=memory/(Sys.word_size/8) in
    let initial=Gc.quick_stat () in
    let budget={check;on_sample;memory_used;bytes=memory;next_sample=0.;checks=0;collections=0;gc_seconds=0.;
      peak_heap_bytes=0;peak_live_bytes=0;
      sampled_major_words=initial.major_words;sampled_major_collections=initial.major_collections;
      live_sample=None;last_forced_words=None;last_forced_heap=None;
      estimated_live_bytes=0;pressure_skips=0;gc_started=None;
      resident_bytes=0;peak_resident_bytes=0;projection_retries=0;compactions=0} in
    Fun.protect ~finally:(fun () ->
      runtime:=saved;
      last_budget:=Some {budget with check=ignore;on_sample=ignore;memory_used=(fun()->0)};
      Gc.set control) (fun () ->
      runtime:=Some budget;
      Gc.set {control with minor_heap_size=min (8*1024*1024/(Sys.word_size/8))
        (max control.minor_heap_size (words/4096));major_heap_increment=8*1024*1024;
        space_overhead=60;max_overhead=100};
      checkpoint ();
      run ())

  let run_operation ?work ?(adaptive_memo=false) ?(recoverable=false) stats run =
    let countdown=Option.fold ~none:1024 ~some:(min 1024) work in
    let operation={stats;entries=0;entry_limit=memo_limit;
      adaptive_memo=adaptive_memo && Option.is_none work;recoverable;memo_hits=0;initial_growth=false;countdown;work_left=work;clear=[];admit=[];admit_count=0} in
    let previous= !active_operation in
    let started=Unix.gettimeofday() in
    active_operation:=Some(stats,started);
    stats.calls<-stats.calls+1;
    Fun.protect ~finally:(fun()->
      stats.seconds<-stats.seconds+.(Unix.gettimeofday()-.started);
      active_operation:=previous) (fun()->
      let result=run operation in
      flush operation;
      result)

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

  (* Numeric contexts are shared by keys from different invocations. The
     interner itself only keeps them weakly. *)
  type context = { quantified:int list; renamed:(int*int) list; fixed:(int*bool) list; hash:int }
  module Contexts=Weak.Make(struct
    type t=context
    let equal a b=a.quantified=b.quantified && a.renamed=b.renamed && a.fixed=b.fixed
    let hash c=c.hash
  end)
  let contexts=Contexts.create 16
  let context ?(fixed=[]) quantified renamed =
    let hash=List.fold_left (fun h i -> h*65599+i) 0 quantified in
    let hash=List.fold_left (fun h (from,target) -> (h*65599+from)*65599+target) hash renamed in
    let hash=List.fold_left (fun h (i,value)->(h*65599+i)*65599+Bool.to_int value)hash fixed in
    Contexts.merge contexts {quantified;renamed;fixed;hash}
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
  let filter_bits=1 lsl 20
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
    base_limit:int;
    adaptive:bool;
    mutable limit:int;
    mutable last_growth_hits:int;
    mutable current:generation;
    mutable previous:generation;
  }
  let cache ?(limit=generation_limit) ?(adaptive=false) ()=
    {stats=counters ();base_limit=limit;adaptive;limit;last_growth_hits=0;
     current=generation ();previous=generation ()}
  (* AND and OR use the same normalized conjunction keys, with the
     combined capacity of their former persistent generations. *)
  let and_cache=cache ~limit:(2*generation_limit) () and exists_cache=cache ~adaptive:true () and flip_cache=cache ~adaptive:true ()
  let assign_cache=cache ~adaptive:true ()
  let restrict_cache=cache ~adaptive:true ()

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
    if Persistent.length cache.current.values>=cache.limit
       && not (Persistent.mem cache.current.values key) then begin
      let hits=cache.stats.current_hits+cache.stats.previous_hits in
      let grow=match !runtime with
        | Some budget when cache.adaptive && cache.limit<524288 &&
            hits-cache.last_growth_hits>=cache.limit/32 &&
            budget.resident_bytes<threshold budget 65 &&
            budget.estimated_live_bytes<threshold budget 55 ->
          cache.limit<-2*cache.limit;cache.last_growth_hits<-hits;true
        | _->false in
      if not grow then begin
        let reusable=cache.previous in
        (match !runtime with
         | Some budget when cache.adaptive && budget.resident_bytes>=threshold budget 80 ->
           cache.limit<-max cache.base_limit (cache.limit/2);
           Persistent.reset reusable.values
         | _->Persistent.clear reusable.values);
        Bytes.fill reusable.filter 0 (Bytes.length reusable.filter) '\000';
        cache.previous<-cache.current;
        cache.current<-reusable;
        cache.stats.rotations<-cache.stats.rotations+1
      end
    end;
    register cache.current (filter_index pair.hash);
    Persistent.replace cache.current.values key weak

  let lookup cache context_at level (pair:pair) =
    let i=filter_index pair.hash in
    let current=contains cache.current i and previous=contains cache.previous i in
    if not (current || previous) then begin
      cache.stats.misses<-cache.stats.misses+1;
      None
    end else
      let key=context_at level,pair in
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
      let active=match !active_operation with
        | Some(current,started) when current==stats->Unix.gettimeofday()-.started
        | _->0. in
      ["calls",stats.calls;"microseconds",int_of_float (stats.seconds*.1e6);
       "active_microseconds",int_of_float (active*.1e6);
       "local_hits",stats.local_hits;"current_hits",stats.current_hits;
       "previous_hits",stats.previous_hits;"misses",stats.misses;
       "admissions",stats.admissions;"promotions",stats.promotions;
       "rotations",stats.rotations;"memo_rotations",stats.memo_rotations;
       "max_memo_entries",stats.max_memo_entries;"memo_growths",stats.memo_growths;
       "suffix_reuses",stats.suffix_reuses;"suffix_conjunctions",stats.suffix_conjunctions;
       "fallbacks",stats.fallbacks;"batch_calls",stats.batch_calls;"batch_sources",stats.batch_sources;
       "memory_checks",stats.memory_checks;
       "major_collections",stats.major_collections;
       "current_entries",current;"previous_entries",previous] in
    let persistent name cache =
      name,("generation_capacity",cache.limit)::fields cache.stats (Persistent.length cache.current.values) (Persistent.length cache.previous.values) in
    ["or",fields or_stats 0 0;
     persistent "and" and_cache;persistent "and_exists" exists_cache;
     persistent "and_exists_flip" flip_cache; persistent "and_exists_assign" assign_cache;
     "and_exists_assign_except",fields fresh_assign_stats 0 0;
     "intersects",fields intersects_stats (Binary.length !intersection_current) (Binary.length !intersection_previous);
     "rename",fields rename_stats 0 0;"count",fields count_stats 0 0;
     "fixed_insert",fields fixed_insert_stats 0 0;
     persistent "restrict_constants" restrict_cache;
     "count_exact",fields exact_count_stats 0 0;"count_nodes",fields node_count_stats 0 0;
     "iter",fields iter_stats 0 0;"close_below",fields suffix_stats 0 0;
     "polarity_flip",fields polarity_stats 0 0;"swap",fields swap_stats 0 0]

  let next_id=ref 0

  let memory_statistics () =
    match !runtime, !last_budget with
    | None,None -> []
    | Some budget,_ | None,Some budget ->
      let active_gc=Option.fold ~none:0 ~some:(fun started->
        int_of_float ((Unix.gettimeofday()-.started)*.1e6))budget.gc_started in
      ["budget_bytes",budget.bytes;"checks",budget.checks;"major_collections",budget.collections;
       "gc_microseconds",int_of_float (budget.gc_seconds*.1e6);"active_gc_microseconds",active_gc;
       "estimated_live_bytes",budget.estimated_live_bytes;"gc_pressure_skips",budget.pressure_skips;
       "resident_bytes",budget.resident_bytes;"peak_resident_bytes",budget.peak_resident_bytes;
       "projection_retries",budget.projection_retries;"compactions",budget.compactions;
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
    context_at:int -> context;
    local:entry Binary.t Lazy.t;
  }

  let binary_memo operation persistent context_at capacity =
    lazy {persistent;context_at;local=memo operation (fun () -> Binary.create capacity) Binary.reset}

  let[@inline always] memo_pair ?(admit_root=false) operation get_memo a b compute =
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
        operation.memo_hits<-operation.memo_hits+1;
        persistent.stats.local_hits<-persistent.stats.local_hits+1;
        if not entry.reused then begin
          entry.reused<-true;
          let key=memo.context_at (max (top a) (top b)),pair in
          admit operation (fun () ->
            persistent.stats.admissions<-persistent.stats.admissions+1;
            store persistent key (weak_result entry.result))
        end;
        entry.result
      | None ->
        match lookup persistent memo.context_at (max (top a) (top b)) pair with
        | Some result -> result
        | None ->
          let result=compute () in
          reserve operation;
          Binary.add table pair {result;reused=admit_root};
          if admit_root then begin
            let key=memo.context_at (max (top a) (top b)),pair in
            admit operation (fun()->
              persistent.stats.admissions<-persistent.stats.admissions+1;
              store persistent key (weak_result result))
          end;
          result

  let rec conjunction ?(admit_root=false) operation cache a b =
    match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logand x y)
    | Leaf 0L,_ | _,Leaf 0L -> f
    | Leaf (-1L),other | other,Leaf (-1L) -> other
    | Edge (x,xn),Edge (y,yn) when x==y -> if xn=yn then a else f
    | _ ->
      memo_pair ~admit_root operation cache a b (fun ()->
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

  (* Satisfiability of the conjunction needs no result nodes. Numeric keys
     are safe across collections since decision identities are never reused. *)
  let intersects a b =
    let stats=intersects_stats in
    let remember key result =
      if not(Binary.mem !intersection_current key) then begin
        if Binary.length !intersection_current>=generation_limit then begin
          let previous= !intersection_previous in
          Binary.clear previous;
          intersection_previous:= !intersection_current;
          intersection_current:=previous;
          stats.rotations<-stats.rotations+1
        end;
        Binary.replace !intersection_current key result;
        stats.admissions<-stats.admissions+1
      end in
    run_operation stats (fun operation->
      let local=memo operation (fun()->Binary.create 32) Binary.reset in
      let rec visit a b =
        match a,b with
        | Leaf x,Leaf y->Int64.logand x y<>0L
        | Leaf 0L,_ | _,Leaf 0L->false
        | Leaf (-1L),_ | _,Leaf (-1L)->true
        | Edge(x,xn),Edge(y,yn) when x==y->xn=yn
        | _->
          tick operation;
          let key=pair_key a b and table=Lazy.force local in
          match Binary.find_opt table key with
          | Some result->
            stats.local_hits<-stats.local_hits+1;
            remember key result;
            result
          | None->
            match Binary.find_opt !intersection_current key with
            | Some result->stats.current_hits<-stats.current_hits+1;result
            | None->
              match Binary.find_opt !intersection_previous key with
              | Some result->
                stats.previous_hits<-stats.previous_hits+1;
                stats.promotions<-stats.promotions+1;
                remember key result;
                result
              | None->
                stats.misses<-stats.misses+1;
                let _,ah,al,bh,bl=split (max (top a) (top b)) a b in
                let result=visit ah bh || visit al bl in
                reserve operation;
                Binary.replace table key result;
                result in
      let result=visit a b in
      (match a,b with
       | Leaf _,Leaf _->()
       | _->remember (pair_key a b) result);
      result)

  let boolean operation = binary_memo operation and_cache (fun _->no_context) 16

  (* Root results are useful across independent invocations. Admit the
     normalized conjunction result once, using the same weak-node cache as
     recursive Boolean work. OR needs no separate keys or result wrappers. *)
  let boolean_root operation cache a b=conjunction ~admit_root:true operation cache a b

  let conjunction_root ?work a b = match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logand x y)
    | Leaf 0L,_ | _,Leaf 0L -> f
    | Leaf (-1L),other | other,Leaf (-1L) -> other
    | Edge (x,xn),Edge (y,yn) when x==y -> if xn=yn then a else f
    | _ -> run_operation ?work ~adaptive_memo:true and_cache.stats (fun operation ->
      boolean_root operation (boolean operation) a b)
  let (&&&) a b=conjunction_root a b
  let union operation cache a b = match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logor x y)
    | _ ->not' (boolean_root operation cache (not' a) (not' b))
  let (|||) a b = match a,b with
    | Leaf x,Leaf y -> Leaf (Int64.logor x y)
    | _ -> run_operation ~adaptive_memo:true or_stats (fun operation -> union operation (boolean operation) a b)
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
      run_operation ~adaptive_memo:true and_cache.stats (fun operation ->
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

  (* Close each distinct suffix below a block's highest modified/read bit.
     The higher prefix is unchanged, so the same suffix can be shared by
     any number of prefix contexts. Cache only for this traversal. *)
  let close_below ~level ~close root = run_operation suffix_stats (fun _ ->
    let level=max 5 level in
    let cache=Unary.create 128 in
    let hits=ref 0 and closures=ref 0 in
    let check=traversal_check () in
    let exception Abandon in
    let rec visit value =
      check();
      if equals value f then f else match Unary.find_opt cache value with
      | Some result->incr hits;result
      | None->
        if Unary.length cache>=memo_limit then raise Abandon;
        let result=match value with
          | Edge (node,negated) when node.index>level->
            let high,low=branches node negated in
            let high=visit high in
            let low=visit low in
            make node.index node.variable high low
          | _->
            incr closures;
            let result=close ~check:(fun () -> !operation_check ();check ()) value in
            if top result>level then raise Abandon;
            result in
        Unary.replace cache value result;
        result in
    try let result=visit root in Some(result,!closures,!hits) with Abandon->None)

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
  let count_exact vars root = run_operation exact_count_stats (fun _->
    Exact_count.count_with_limits ~check:(traversal_check ()) ~max_entries:memo_limit vars root)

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

  let iter yield vars root = run_operation iter_stats (fun _ ->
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
    loop [] (List.sort Var.compare vars) root)

  (* Interned identities can be sparse after collection. Allocate bitmap
     pages only for the identities visited by this call. *)
  let count_nodes root = run_operation node_count_stats (fun _ ->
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
    visit 0 root [])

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

  let rename_variables variables root =
    if VarsMap.is_empty variables then root
    else run_operation rename_stats (fun operation -> rename_checked operation variables root)

  (* Reencode a marking set after widening fields. The target order is
     preserved, and all newly introduced axes are fixed to zero, including
     those skipped by an original decision edge or below a terminal. *)
  let rename_with_zeros_many ?(on_root=fun _ _->()) ~mapping ~zeros roots =
    let zeros=List.sort_uniq (fun a b->Int.compare (index a) (index b))zeros
      |> List.map(fun v->index v,v) |> Array.of_list in
    let mapping=List.sort(fun (a,_) (b,_)->Int.compare (index a) (index b))mapping in
    let targets=Hashtbl.create (List.length mapping) in
    let identity=ref true in
    let previous_source=ref (-1) and previous_target=ref (-1) and rank=ref 0 in
    List.iter(fun (source,target)->
      let source=index source and destination=index target in
      if source<= !previous_source || destination<= !previous_target then
        invalid_arg "Table: invalid widening variable order";
      while !rank<Array.length zeros && fst zeros.(!rank)<destination do
        incr rank
      done;
      if !rank<Array.length zeros && fst zeros.(!rank)=destination then
        invalid_arg "Table: widening zero overlaps a retained variable";
      Hashtbl.add targets source (destination,target,!rank);
      if source<>destination then identity:=false;
      previous_source:=source;previous_target:=destination)mapping;
    (* A pair (old suffix, number of zero axes before its parent) determines
       the transferred suffix. Keep the memo for the full traversal: rotating
       it on a wide DAG would repeatedly rebuild the same shared subgraphs. *)
    let memo=Array.init (Array.length zeros+1)(fun _->Unary.create 16) in
    run_operation rename_stats (fun operation->
      let rec visit limit value =
        tick operation;
        if equals value f then f
        else if !identity && limit=0 then value else
        match Unary.find_opt memo.(limit) value with
        | Some result->result
        | None->
          let source=match value with Edge (node,_)->node.index | Leaf bits->leaf_top bits in
          let target=if source<0 then None else
            match Hashtbl.find_opt targets source with
            | Some _ as target->target
            | None->invalid_arg "Table: missing widening variable" in
          let below=match target with None->0 | Some(_,_,rank)->rank in
          if limit<below then invalid_arg "Table: invalid widening suffix";
          let result=
            if limit>below then begin
              let idx,v=zeros.(limit-1) in
              make idx v f (visit (limit-1) value)
            end else match target,view value with
              | None,`Terminal truth->if truth then t else f
              | Some(idx,v,_),`Node(_,high,low)->
                let high=visit below high in
                let low=visit below low in
                make idx v high low
              | _->assert false in
          Unary.replace memo.(limit) value result;
          result in
      List.mapi(fun i root->
        let result=visit (Array.length zeros) root in
        on_root i result;
        result)roots)

  let rename_with_zeros ~mapping ~zeros root =
    match rename_with_zeros_many ~mapping ~zeros [root] with
    | [result]->result
    | _->assert false

  (* A recursive suffix cannot see source axes above its highest index.
     Intern only the remaining quantification, renaming and fixed assignment. *)
  let suffix_context ?(fixed=[]) quantified renamed =
    let contexts_by_top=Hashtbl.create 32 in
    let rec suffix level index = function
      | head::tail when index head>level->suffix level index tail
      | rest->rest in
    fun level->match Hashtbl.find_opt contexts_by_top level with
      | Some parameters->parameters
      | None->
        let parameters=context ~fixed:(suffix level fst fixed)
          (suffix level Fun.id quantified) (suffix level fst renamed) in
        Hashtbl.add contexts_by_top level parameters;parameters

  let prepare_project operation persistent quantified mask variables =
    let mapping=not (VarsMap.is_empty variables) in
    let last_renamed=match VarsMap.min_binding_opt variables with
      | None -> -1 | Some (v,_) -> index v in
    let first_quantified=Option.fold ~none:max_int ~some:index (VarsSet.max_elt_opt quantified) in
    let first_renamed=Option.fold ~none:max_int ~some:(fun(v,_)->index v) (VarsMap.max_binding_opt variables) in
    let first_changed=min first_quantified first_renamed in
    let parameters=lazy (suffix_context
      (List.map index (VarsSet.elements quantified))
      (List.map (fun (from,target) -> index from,index target) (VarsMap.bindings variables))) in
    let context_at level=(Lazy.force parameters) level in
    let cache=binary_memo operation persistent context_at 32 and boolean=boolean operation
    and moves=lazy (leaf_moves mask.low variables)
    and rename_leaf=lazy (rename operation variables) in
    let remap_leaf bits =
      if not mapping then Leaf bits else
      let moves=Lazy.force moves in
      if moves>=0 then Leaf (permute_leaf moves bits) else (Lazy.force rename_leaf) (Leaf bits) in
    let rec visit ?(admit_root=false) a b =
      match a,b with
      | Leaf x,Leaf y -> remap_leaf (quantify_leaf mask.low (Int64.logand x y))
      | Leaf 0L,_ | _,Leaf 0L -> f
      | Edge (x,xn),Edge (y,yn) when x==y && xn<>yn -> f
      | _ when max (top a) (top b)<first_changed->
        (* Quantification and renaming only affect higher axes. The
           remaining conjunction can share its original suffixes. *)
        (match a,b with
         | Leaf (-1L),other | other,Leaf (-1L)->
           operation.stats.suffix_reuses<-operation.stats.suffix_reuses+1;other
         | _ when equals a b->
           operation.stats.suffix_reuses<-operation.stats.suffix_reuses+1;a
         | _->
           operation.stats.suffix_conjunctions<-operation.stats.suffix_conjunctions+1;
           conjunction operation boolean a b)
      | _ ->
        memo_pair ~admit_root operation cache a b (fun ()->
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
    fun a b->visit ~admit_root:true a b

  let project operation persistent quantified mask variables a b =
    prepare_project operation persistent quantified mask variables a b

  let project_root ?work vars a b =
    if VarsSet.is_empty vars then conjunction_root ?work a b else
    match a,b with
    | Leaf x,Leaf y -> Leaf (quantify_leaf (low_mask vars) (Int64.logand x y))
    | _ -> run_operation ?work ~adaptive_memo:true exists_cache.stats (fun operation ->
      project operation exists_cache vars (make_mask vars) VarsMap.empty a b)
  let and_exists vars a b=project_root vars a b
  let and_exists_many vars root sources =
    if VarsSet.is_empty vars then Array.map (fun source->root &&& source) sources
    else run_operation ~adaptive_memo:true exists_cache.stats (fun operation->
      exists_cache.stats.batch_calls<-exists_cache.stats.batch_calls+1;
      exists_cache.stats.batch_sources<-exists_cache.stats.batch_sources+Array.length sources;
      let project=prepare_project operation exists_cache vars (make_mask vars) VarsMap.empty in
      Array.map (project root) sources)
  let and_exists_bounded ~work vars a b =
    if work<=0 then None else
    try Some(project_root ~work vars a b) with Work_limit->None
  let and_exists_many_bounded ~work vars root sources =
    let rec loop i acc =
      if i=Array.length sources then Array.of_list(List.rev acc)
      else match and_exists_bounded ~work vars root sources.(i) with
      | None->Array.of_list(List.rev acc)
      | Some result->loop(i+1)(result::acc) in
    loop 0 []
  let project_flip ?work vars map a b =
    if VarsMap.is_empty map then project_root ?work vars a b
    else match a,b with
    | Leaf x,Leaf y ->
      let mask=low_mask vars in
      let bits=quantify_leaf mask (Int64.logand x y) in
      let moves=leaf_moves mask map in
      if moves>=0 then Leaf (permute_leaf moves bits) else rename_variables map (Leaf bits)
    | _ ->
      run_operation ?work ~adaptive_memo:true flip_cache.stats (fun operation ->
        let mask=make_mask vars in
        try project operation flip_cache vars mask map a b with Rename_order ->
          release operation;
          rename_checked operation map (project operation exists_cache vars mask VarsMap.empty a b))
  let and_exists_flip vars map a b=project_flip vars map a b
  let and_exists_flip_bounded ~work vars map a b=
    if work<=0 then None else
    try Some(project_flip ~work vars map a b) with Work_limit->None
  let insert_fixed_cube high_fixed low_cube root =
    run_operation ~adaptive_memo:true fixed_insert_stats (fun operation->
      let caches=Array.init (Array.length high_fixed+1)(fun _->
        memo operation (fun()->Unary.create 32) Unary.reset) in
      let assign (i,v,value) result=if value then make i v result f else make i v f result in
      let rec visit remaining root =
        if equals root f || (remaining=0 && low_cube=(-1L)) then root else begin
          tick operation;
          let cache=Lazy.force caches.(remaining) in
          match Unary.find_opt cache root with
          | Some result->
            operation.memo_hits<-operation.memo_hits+1;
            operation.stats.local_hits<-operation.stats.local_hits+1;
            result
          | None->
            let highest=top root in
            let result=
              if remaining>0 && let i,_,_=high_fixed.(remaining-1) in i>highest then
                assign high_fixed.(remaining-1) (visit (remaining-1) root)
              else match root with
              | Leaf bits->Leaf(Int64.logand bits low_cube)
              | Edge(node,negated)->
                let high,low=branches node negated in
                make node.index node.variable (visit remaining high) (visit remaining low) in
            reserve operation;
            Unary.replace cache root result;
            result
        end in
      visit (Array.length high_fixed) root)

  (* Existentially eliminate the old values and install a cube of new
     values in the same ordered traversal. The remaining assigned axes are
     determined by the two input roots, so the pair memo stays valid even
     when an input skips some of the assigned axes. *)
  let cube_bindings vars assigned =
    let rec bindings value acc =
      match view value with
      | `Terminal true->Some acc
      | `Node(v,high,low) when equals low f && VarsSet.mem v vars->
        bindings high ((v,true)::acc)
      | `Node(v,high,low) when equals high f && VarsSet.mem v vars->
        bindings low ((v,false)::acc)
      | _->None in
    bindings assigned []

  let and_exists_assign vars a b assigned =
    if equals assigned f then f else
    match cube_bindings vars assigned with
    | None->assigned &&& and_exists vars a b
    | Some []->and_exists vars a b
    | Some fixed->
      let mask=make_mask vars in
      let first_quantified=Option.fold ~none:max_int ~some:index (VarsSet.max_elt_opt vars) in
      let low_cube=List.fold_left(fun bits (v,value)->
        let i=index v in
        if i>=6 then bits else Int64.logand bits
          (if value then axes.(i) else Int64.lognot axes.(i)))(-1L)fixed in
      let high_fixed=List.filter_map(fun (v,value)->
        let i=index v in if i<6 then None else Some(i,v,value))fixed |>Array.of_list in
      let parameters=lazy (suffix_context
        ~fixed:(List.map(fun(v,value)->index v,value)fixed |> List.sort (fun (a,_) (b,_)->Int.compare b a))
        (List.map index (VarsSet.elements vars)) []) in
      let context_at level=(Lazy.force parameters) level in
      try run_operation ~adaptive_memo:true ~recoverable:true assign_cache.stats (fun operation->
        let cache=binary_memo operation assign_cache context_at 32 and boolean=boolean operation in
        let assign (i,v,value) result=if value then make i v result f else make i v f result in
        let rec visit ?(admit_root=false) remaining a b =
          if equals a f || equals b f then f else
          let highest=max (top a) (top b) in
          if remaining>0 && let i,_,_=high_fixed.(remaining-1) in i>highest then begin
            tick operation;
            assign high_fixed.(remaining-1) (visit (remaining-1) a b)
          end else match a,b with
          | Leaf x,Leaf y->
            Leaf(Int64.logand low_cube (quantify_leaf mask.low (Int64.logand x y)))
          | Edge(x,xn),Edge(y,yn) when x==y && xn<>yn->f
          | _ when highest<first_quantified->
            operation.stats.suffix_conjunctions<-operation.stats.suffix_conjunctions+1;
            conjunction operation boolean a b
          | _->
            memo_pair ~admit_root operation cache a b (fun()->
              let v,ah,al,bh,bl=split highest a b in
              let fixed=remaining>0 && let i,_,_=high_fixed.(remaining-1) in i=highest in
              let next=if fixed then remaining-1 else remaining in
              let high=visit next ah bh in
              if highest<=mask.last && mask.selected highest then begin
                let result=if equals high t then t else union operation boolean high (visit next al bl) in
                if fixed then assign high_fixed.(remaining-1) result else result
              end else make highest v high (visit next al bl)) in
        visit ~admit_root:true (Array.length high_fixed) a b)
      with Projection_pressure->
        (* Retry from the original inputs after the partial result and its
           strong memos have been unwound. The separated projection can
           keep its unconstrained suffixes shared; installing the fixed
           cube then needs only a unary traversal. *)
        assign_cache.stats.fallbacks<-assign_cache.stats.fallbacks+1;
        Option.iter(fun budget->
          let compact=sample_resident budget>=threshold budget 85 in
          collect_budget ~compact budget None)!runtime;
        insert_fixed_cube high_fixed low_cube (and_exists vars a b)

  (* For a complete constant assignment, exclusion of known targets
     distributes over existential projection. Traverse the known set in
     the target frame while reading the two other roots in the source
     frame. This avoids constructing images of already reached states. *)
  let and_exists_assign_except vars a b assigned known =
    let fallback ()=and_exists_assign vars a b assigned &&& not' known in
    if equals known t || equals assigned f then f else
    if equals known f then and_exists_assign vars a b assigned else
    match cube_bindings vars assigned with
    | Some fixed when List.length fixed=VarsSet.cardinal vars->
      let mask=make_mask vars in
      let low_cube=List.fold_left(fun bits (v,value)->
        let i=index v in
        if i>=6 then bits else Int64.logand bits
          (if value then axes.(i) else Int64.lognot axes.(i)))(-1L)fixed in
      let high_fixed=List.filter_map(fun(v,value)->
        let i=index v in if i<6 then None else Some(i,v,value))fixed |> Array.of_list in
      let assign (i,v,value) result=if value then make i v result f else make i v f result in
      let at idx = function
        | Edge(n,negated) when n.index=idx->branches n negated
        | root->root,root in
      let opposite a b=match a,b with
        | Edge(x,xn),Edge(y,yn)->x==y && xn<>yn
        | Leaf x,Leaf y->x=Int64.lognot y
        | _->false in
      let compute a b known=run_operation ~adaptive_memo:true ~recoverable:true fresh_assign_stats (fun operation->
        let cache=memo operation (fun()->Ternary.create 32) Ternary.reset
        and boolean=boolean operation in
        let rec visit remaining a b known =
          if equals a f || equals b f || equals known t || opposite a b then f else
          if remaining=0 && mask.low=0 && (equals a known || equals b known) then f else
          let highest=max (top known) (max (top a) (top b)) in
          if remaining>0 && let i,_,_=high_fixed.(remaining-1) in i>highest then begin
            tick operation;
            assign high_fixed.(remaining-1) (visit (remaining-1) a b known)
          end else match a,b,known with
          | Leaf x,Leaf y,Leaf z->
            Leaf(Int64.logand (Int64.lognot z)
              (Int64.logand low_cube (quantify_leaf mask.low (Int64.logand x y))))
          | _ when remaining=0 && mask.low=0 && equals a t->
            conjunction operation boolean b (not' known)
          | _ when remaining=0 && mask.low=0 && equals b t->
            conjunction operation boolean a (not' known)
          | _ when remaining=0 && mask.low=0 && equals known f->
            conjunction operation boolean a b
          | _->
            tick operation;
            let table=Lazy.force cache and key=a,b,known in
            match Ternary.find_opt table key with
            | Some result->
              operation.memo_hits<-operation.memo_hits+1;
              operation.stats.local_hits<-operation.stats.local_hits+1;
              result
            | None->
              operation.stats.misses<-operation.stats.misses+1;
              let ah,al=at highest a and bh,bl=at highest b and kh,kl=at highest known in
              let result=
                if remaining>0 && let i,_,_=high_fixed.(remaining-1) in i=highest then begin
                  let _,_,value=high_fixed.(remaining-1) in
                  let target=if value then kh else kl in
                  let high=visit (remaining-1) ah bh target in
                  let projected=if equals high t then t else union operation boolean high
                    (visit (remaining-1) al bl target) in
                  assign high_fixed.(remaining-1) projected
                end else
                  let variable=match a,b,known with
                    | Edge(n,_),_,_ when n.index=highest->n.variable
                    | _,Edge(n,_),_ when n.index=highest->n.variable
                    | _,_,Edge(n,_)->n.variable
                    | _->assert false in
                  make highest variable (visit remaining ah bh kh) (visit remaining al bl kl) in
              reserve operation;
              Ternary.replace table key result;
              result in
        visit (Array.length high_fixed) a b known) in
      (* Split a source set into disjoint nonempty parts by its first
         branching axis. Fixed prefixes and all suffix DAGs stay shared. *)
      let rec partition root=match view root with
        | `Terminal _->None
        | `Node(v,high,low)->
          let i=index v in
          if equals high f then
            Option.map(fun (a,b)->make i v f a,make i v f b)(partition low)
          else if equals low f then
            Option.map(fun (a,b)->make i v a f,make i v b f)(partition high)
          else Some(make i v high f,make i v f low) in
      let rec solve a b known =
        try compute a b known with Projection_pressure->
          fresh_assign_stats.fallbacks<-fresh_assign_stats.fallbacks+1;
          Option.iter(fun budget->
            let resident=sample_resident budget in
            collect_budget ~compact:(resident>=threshold budget 80 && resident<threshold budget 90) budget None)!runtime;
          match partition a with
          | Some(left,right)->solve left b known ||| solve right b known
          | None->
            match partition b with
            | Some(left,right)->solve a left known ||| solve a right known
            | None->raise Out_of_memory in
      solve a b known
    | _->fallback ()

  let remove_variables vars a = and_exists vars a t

  let restrict_constants bindings =
    let fixed=VarsMap.from_list bindings in
    let bindings=VarsMap.bindings fixed in
    let low=List.filter_map(fun(v,value)->
      let i=index v in if i<6 then Some(i,value) else None)bindings in
    let first=List.fold_left(fun first(v,_)->min first(index v))max_int bindings in
    let parameters=lazy (suffix_context
      ~fixed:(List.map(fun(v,value)->index v,value)bindings) [] []) in
    let context_at level=(Lazy.force parameters) level in
    fun root->run_operation ~adaptive_memo:true restrict_cache.stats (fun operation->
      let cache=binary_memo operation restrict_cache context_at 32 in
      let rec visit ?(admit_root=false) root =
        if top root<first || equals root f || equals root t then root else
        match root with
        | Leaf bits->Leaf(List.fold_left(fun bits(i,value)->
            let high,low=cofactors i bits in if value then high else low)bits low)
        | Edge(n,negated)->
          (* A cofactor commutes with complementation. Cache the regular
             decision once and restore the caller's polarity on return. *)
          let result=memo_pair ~admit_root operation cache (Edge(n,false)) t (fun()->
            match VarsMap.find_opt n.variable fixed with
            | Some value->visit(if value then n.high else n.low)
            | None->make n.index n.variable (visit n.high) (visit n.low)) in
          if negated then not' result else result in
      visit ~admit_root:true root)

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

open Interface_plan
open Interface_diagram_types

let rec union ~intern ~memoization ~union_cache a b =
    if a.id=b.id || b.id=0 then a else if a.id=0 then b
    else
      let ()=assert (a.level=b.level && a.encoding=b.encoding) in
      let key=if a.id<b.id then a.id,b.id else b.id,a.id in
      memoization.temporary union_cache key (fun ()->
        let rec merge a b = match a,b with
          | xs,[] | [],xs -> xs
          | (x,u)::xs,(y,v)::ys ->
            if x<y then (x,u)::merge xs b
            else if y<x then (y,v)::merge a ys
            else (x,union ~intern ~memoization ~union_cache u v)::merge xs ys in
        intern a.level (merge a.edges b.edges))

let rec diff ~diff_cache ~empty ~intern ~memoization a b =
    if a.id=b.id || a.id=0 then empty else if b.id=0 then a
    else memoization.temporary diff_cache (a.id,b.id) (fun ()->
      assert (a.level=b.level && a.encoding=b.encoding);
      let rec subtract a b = match a,b with
        | [],_ -> []
        | xs,[] -> xs
        | (x,u)::xs,(y,v)::ys ->
          if x<y then (x,u)::subtract xs b
          else if y<x then subtract a ys
          else let child=diff ~diff_cache ~empty ~intern ~memoization u v in
            if child.id=0 then subtract xs ys else (x,child)::subtract xs ys in
      intern a.level (subtract a.edges b.edges))

let rec insert ~empty ~insertion_cache ~intern ~memoization after label node =
    if node.id=0 then empty
    else if node.level=after then intern (node.level-1) [label,node]
    else match node.edges with
      | (head,_)::_ when label<=head -> intern (node.level-1) [label,node]
      | _ ->
        memoization.temporary insertion_cache (after,label,node.id) (fun ()->
          let rec shift = function
            | (other,child)::tail when other<label -> (other,insert ~empty ~insertion_cache ~intern ~memoization after label child)::shift tail
            | [] -> []
            | tail -> [label,intern node.level tail] in
          intern (node.level-1) (shift node.edges))

let rec insert_count ~encode ~histogram_insertions ~intern ~radix ~memoization after label count node =
    if node.id=0 || count=0 then node
    else if node.level=after then intern (node.level-count) [encode label count,node]
    else memoization.temporary histogram_insertions (after,label,count,node.id) (fun ()->
      let rec smaller = function
        | (key,child)::tail when key/radix<label -> (key,insert_count ~encode ~histogram_insertions ~intern ~radix ~memoization after label count child)::smaller tail
        | tail->equal [] tail
      and equal matched = function
        | (key,child)::tail when key/radix=label ->
          equal ((encode label (count+key mod radix),child)::matched) tail
        | [] -> List.rev matched
        | tail -> (encode label count,intern node.level tail)::List.rev matched in
      intern (node.level-count) (smaller node.edges))

let insert_edge ~empty ~histogram ~insert ~insert_count after label count node =
    if node.id=0 then empty
    else if histogram.(node.level-count) then insert_count after label count node
    else insert after label node

let by_interface ~add ~canonical ~canonicalized_outputs ~diff ~empty ~intern ~(plan:plan) ~renamings ~reused_slices ~stabilizer ~tick ~union ?reached root evaluate =
    let output=ref Int_map.empty in
    let append image=Int_map.iter (fun label branch->output:=add label branch !output) image in
    (match reached with
    | Some reached when plan.resources<>[]->
      let pending=ref Int_map.empty in
      List.iter (fun (source,suffix)->
        Int_map.iter (fun label branch->
          if source=label then output:=add label branch !output
          else begin
            let representative,rename=canonical label in
            if representative<>label then incr canonicalized_outputs;
            pending:=add representative (rename branch) !pending
          end
        ) (evaluate source suffix)
      ) root.edges;
      let previous=Int_map.of_list reached.edges in
      Int_map.iter (fun label branch->
        let known=Option.value ~default:empty (Int_map.find_opt label previous) in
        let swaps=stabilizer label in
        let rec close covered frontier =
          if frontier.id=0 then covered else
            let image=List.fold_left (fun acc rename->union acc (rename frontier)) empty swaps in
            let next=diff (diff image covered) known in
            close (union covered next) next in
        let fresh=diff branch known in
        output:=add label (close fresh fresh) !output
      ) !pending
    | _ when renamings=[] ->
      List.iter (fun (label,suffix)->append (evaluate label suffix)) root.edges
    | _ ->
      let present=Hashtbl.create 128 and seen=Hashtbl.create 128 in
      List.iter (fun (label,_)->Hashtbl.add present label ()) root.edges;
      let pending=Queue.create () in
      List.iter (fun (label,suffix)->
        if not(Hashtbl.mem seen label) then begin
          let root_image=evaluate label suffix in
          Hashtbl.add seen label ();
          Queue.push (label,root_image) pending;
          while not(Queue.is_empty pending) do
            tick ();
            let source,image=Queue.take pending in
            append image;
            List.iter (fun (shared,rename)->
              let dest=shared source in
              if Hashtbl.mem present dest && not(Hashtbl.mem seen dest) then begin
                Hashtbl.add seen dest ();
                incr reused_slices;
                let transported=Int_map.fold (fun label suffix result->
                  Int_map.add (shared label) (rename suffix) result
                ) image Int_map.empty in
                Queue.push (dest,transported) pending
              end
            ) renamings
          done
        end
      ) root.edges
    );
    intern 0 (Int_map.bindings !output)

let image_actions ~action_profiles ~action_profiles_built ~action_profiles_reused ~classes_by_level ~guard_slots ~guards ~relation ~tick ~unguarded ~local_steps marking =
    let active=List.fold_left(fun active (slot,tokens)->
      List.fold_left(fun active (needed,id)->
        tick ();
        let guard,_=guards.(id) in
        if Z.geq tokens needed && enabled {guard;delta=[]} marking then id::active else active
      )active guard_slots.(slot)) !unguarded marking |> List.sort Int.compare in
    let key=local_steps,active in
    match Hashtbl.find_opt action_profiles key with
    | Some profile->incr action_profiles_reused;profile
    | None->
      if Hashtbl.length action_profiles>=128 then Hashtbl.reset action_profiles;
      incr action_profiles_built;
      let grouped=Hashtbl.create 32 in
      List.iter(fun id->
        List.iter(fun (level,delta,r)->
          tick ();
          if local_steps || delta<>[] then begin
            let key=level,delta in
            let previous=Option.value ~default:[] (Hashtbl.find_opt grouped key) in
            Hashtbl.replace grouped key (r::previous)
          end)(snd guards.(id)))active;
      let profile=Hashtbl.to_seq grouped |> List.of_seq |> List.sort(fun (a,_) (b,_)->compare a b)
        |> List.map(fun ((level,delta),rs)->
          let class_=classes_by_level.(level) in
          let r=match class_,rs with
            | None,r::_ | Some _,[r]->r
            | _->List.concat_map (fun r->r.effects) rs |> List.sort_uniq compare |> relation in
          class_,delta,r) in
      Hashtbl.add action_profiles key profile;
      profile

let closure_profile ~active_closure ~closure_costs ~(plan:plan) () =
    let active=Option.map(fun (level,started)->level,Unix.gettimeofday()-.started) !active_closure in
    Array.to_list (Array.mapi(fun level cost->level,cost)closure_costs)
    |> List.filter(fun (_,cost)->cost.searches>0)
    |> List.sort(fun (_,a) (_,b)->Int.compare b.markings a.markings)
    |> List.filteri(fun i (level,_)->i<8 || Option.fold ~none:false ~some:(fun (p,_)->p=level)active)
    |> List.map(fun (level,cost)->
      let running=match active with Some(p,seconds) when p=level->seconds | _->0. in
      `Assoc["block",`Int level;"places",`Int plan.widths.(level);
        "searches",`Int cost.searches;"markings_examined",`Int cost.markings;
        "seconds",`Float(cost.elapsed+.running)])

let closure ~active_closure ~closure_costs ~local_closures ~memoization ~targets ~tick relations =
    let key=List.map (fun r->r.index) relations |> List.sort_uniq Int.compare in
    memoization.memo local_closures key (fun ()->
      let cache=Hashtbl.create 128 in
      fun level source->
        if relations=[] then [source] else
          memoization.memo cache source (fun ()->
            let seen=Hashtbl.create 16 and pending=Queue.create () in
            let push target=
              if not(Hashtbl.mem seen target) then begin
                Hashtbl.add seen target ();
                Queue.add target pending
              end in
            let cost=closure_costs.(level) and started=Unix.gettimeofday() in
            cost.searches<-cost.searches+1;
            active_closure:=Some(level,started);
            Fun.protect ~finally:(fun ()->
              cost.elapsed<-cost.elapsed+.Unix.gettimeofday()-.started;
              active_closure:=None) (fun ()->
              push source;
              while not(Queue.is_empty pending) do
                tick ();
                let current=Queue.take pending in
                cost.markings<-cost.markings+1;
                List.iter (fun r->List.iter push (targets r current)) relations
              done;
              Hashtbl.to_seq_keys seen |> List.of_seq |> List.sort Int.compare)))

let saturate ~(by_interface : ?reached:diagram -> diagram -> (int -> diagram -> diagram Int_map.t) -> diagram)
  ~closure ~empty ~ends ~get ~insert_edge ~intern ~last ~local_actions ~memoization ~(plan:plan) ~profiles
  ~shared_profiles ~terminal ~union ~unpack frontier =
    if frontier.id=0 then empty else
      let cache=Hashtbl.create 1024 in
      let profile shared = memoization.memo shared_profiles shared (fun ()->
        let marking=get shared in
        let rows=Array.map (fun class_->
          List.filter_map (fun (guard,r)->if enabled guard marking then Some r else None)
            local_actions.(class_.first)
        ) plan.classes in
        let key=Array.map (List.map (fun r->r.index)) rows |> Array.to_list in
        memoization.memo profiles key (fun ()->
          let per_level=Array.make last None in
          Array.iteri (fun i class_->
            if rows.(i)<>[] then
              Array.fill per_level class_.first (class_.after-class_.first) (Some (closure rows.(i)))
          ) plan.classes;
          Hashtbl.length profiles,per_level)) in
      let expand (profile_id,per_level) suffix =
        let copies_cache=Hashtbl.create 128 in
        let rec copies after labels count tail =
          if count=0 then tail else
            match labels with
            | [label]->insert_edge after label count tail
            | _ ->
              memoization.temporary copies_cache (after,labels,count,tail.id) (fun ()->
                let tail=copies after labels (count-1) tail in
                List.fold_left (fun result label->union result (insert_edge after label 1 tail))
                  empty labels) in
        let rec visit node =
          if node.id=1 then terminal else
            memoization.temporary cache (profile_id,node.id) (fun ()->
              match per_level.(node.level) with
              | None -> intern node.level (List.map (fun (label,child)->label,visit child) node.edges)
              | Some local->
                List.fold_left (fun result (label,child)->
                  let label,count=unpack node.level label in
                  let tail=visit child in
                  union result (copies ends.(node.level) (local node.level label) count tail)
                ) empty node.edges) in
        visit suffix in
      (* At fixed interface, independently close each local value of each
         reachable tuple. The DAG preserves the union of those tuples. *)
      by_interface frontier (fun shared suffix->
        Int_map.singleton shared (expand (profile shared) suffix))

let image ~add ~(by_interface : ?reached:diagram -> diagram -> (int -> diagram -> diagram Int_map.t) -> diagram)
  ~column_values ~empty ~encode ~get ~histogram ~image_actions ~insert ~insert_count ~intern ~memoization ~(plan:plan)
  ~skipped_outputs ~targets ~tick ~union ~unpack ~value ~local_steps ~reached frontier =
    let move_cache=Hashtbl.create 1024 and change_cache=Hashtbl.create 1024 in
    let move class_ r suffix =
      let insert=insert class_.after in
      let rec change_histogram node =
        if node.level=class_.after then empty
        else memoization.temporary change_cache (class_.after,r.index,-1,node.id) (fun ()->
          List.fold_left (fun result (key,child)->
            let label,count=unpack node.level key in
            let later=insert_count class_.after label count (change_histogram child) in
            let result=union result later in
            match targets r label with
            | []->result
            | targets->
              let remaining=if count=1 then child
                else intern (node.level+1) [encode label (count-1),child] in
              List.fold_left (fun result target->
                union result (insert_count class_.after target 1 remaining)
              ) result targets
          ) empty node.edges) in
      let rec change previous node =
        if node.level=class_.after then empty
        else memoization.temporary change_cache (class_.after,r.index,previous,node.id) (fun ()->
          List.fold_left (fun result (label,child)->
            let result=union result (insert label (change label child)) in
            if label=previous then result else
              (* Firing from one copy of this local value covers the whole run. *)
              List.fold_left (fun result target->union result (insert target child))
                result (targets r label)
          ) empty node.edges) in
      let rec visit node = memoization.temporary move_cache (class_.first,r.index,node.id) (fun ()->
        if node.level=class_.first then
          if histogram.(node.level) then change_histogram node else change (-1) node
        else
          List.filter_map (fun (label,child)->
            let next=visit child in if next.id=0 then None else Some (label,next)
          ) node.edges |> intern node.level
      ) in
      visit suffix in
    by_interface ~reached frontier (fun shared_id suffix->
      let output=ref Int_map.empty in
      let emit label branch = output:=add label branch !output in
      let marking=get shared_id in
      (* The source slice is closed under swaps of resources with equal
         interface columns. All destinations in such an orbit give the
         same normalized image after closing the destination stabilizer. *)
      let tied=List.concat_map (fun family->
        let columns=column_values marking family and slots=family.columns.(0) in
        List.init (Array.length columns-1) Fun.id |> List.filter_map (fun i->
          if columns.(i)=columns.(i+1) then Some (slots.(i),slots.(i+1)) else None)
      ) plan.resources in
      let choices=Hashtbl.create 16 in
      let representative dest =
        if dest=shared_id || tied=[] then true else
          let keep=memoization.memo choices dest (fun ()->
            let target=get dest in
            let rec ordered a b i =
              if i=Array.length a then true else
              let cmp=Z.compare (Petri.Arcs.weight a.(i) target) (Petri.Arcs.weight b.(i) target) in
              if cmp=0 then ordered a b (i+1) else cmp<0 in
            List.for_all (fun (a,b)->ordered a b 0) tied) in
          if not keep then incr skipped_outputs;
          keep in
      List.iter(fun (class_,delta,r)->
        tick ();
        let destination=value (update marking delta) in
        if representative destination then
          let branch=match class_ with None->suffix | Some class_->move class_ r suffix in
          emit destination branch
      )(image_actions ~local_steps marking);
      !output)

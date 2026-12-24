open Status
type integer = Constant of Z.t | Tokens of string list | Sum of integer list | Product of integer list | Difference of integer * integer
type formula = True | False | Deadlock | Fireable of string list | Le of integer * integer | Neg of formula | And of formula list | Or of formula list | EX of formula | AX of formula | EF of formula | AF of formula | EG of formula | AG of formula | EU of formula * formula | AU of formula * formula
type t = {id:string;formula:formula}
let bounds path =
 let root=Xml.load path in
 if Xml.tag root<>"property-set" then fail Invalid_input "expected property-set";
 List.map(fun p->let id=Xml.text(Xml.one "id" p) in
   let f=Xml.one "formula" p |> Xml.elements in
   match f with [bound] when Xml.tag bound="place-bound" ->
     id,List.map(fun x->if Xml.tag x<>"place" then fail Unsupported "place-bound operand";Xml.text x)(Xml.elements bound)
   | _->fail Unsupported "expected place-bound") (Xml.elements root)
let children=Xml.elements
let unary n=match children n with [x]->x | _->fail Invalid_input ("expected one operand in "^Xml.tag n)
let binary n=match children n with [a;b]->a,b | _->fail Invalid_input ("expected two operands in "^Xml.tag n)
let rec integer n = match Xml.tag n with
 | "integer-constant"->(try Constant(Z.of_string(Xml.text n)) with _->fail Invalid_input "invalid property integer")
 | "tokens-count"->Tokens(List.map (fun x->if Xml.tag x<>"place" then fail Unsupported "tokens-count operand";Xml.text x) (children n))
 | "integer-sum"->Sum(List.map integer (children n))
 | "integer-product"->Product(List.map integer (children n))
 | "integer-difference"->let a,b=binary n in Difference(integer a,integer b)
 | name->fail Unsupported ("integer expression "^name)
let rec parse_formula_with ~linear n =
 let parse_formula=parse_formula_with ~linear in
 match Xml.tag n with
 | "true"->True | "false"->False | "deadlock"->Deadlock
 | "is-fireable"->Fireable(List.map(fun x->if Xml.tag x<>"transition" then fail Unsupported "fireability operand";Xml.text x)(children n))
 | "integer-le"->let a,b=binary n in Le(integer a,integer b)
 | "integer-eq"->let a,b=binary n in let a=integer a and b=integer b in And[Le(a,b);Le(b,a)]
 | "negation"->Neg(parse_formula(unary n))
 | "conjunction"->And(List.map parse_formula(children n))
 | "disjunction"->Or(List.map parse_formula(children n))
 | "exclusive-disjunction"->let a,b=binary n in let a=parse_formula a and b=parse_formula b in Or[And[a;Neg b];And[Neg a;b]]
 | "implication"->let a,b=binary n in Or[Neg(parse_formula a);parse_formula b]
 | "equivalence"->let a,b=binary n in let a=parse_formula a and b=parse_formula b in Or[And[a;b];And[Neg a;Neg b]]
 | "next" when linear->AX(parse_formula(unary n))
 | "finally" when linear->AF(parse_formula(unary n))
 | "globally" when linear->AG(parse_formula(unary n))
 | "until" when linear->
   AU(parse_formula(unary(Xml.one "before" n)),parse_formula(unary(Xml.one "reach" n)))
 | "all-paths" when linear->parse_formula(unary n)
 | "exists-path" when linear->fail Unsupported "existential LTL"
 | "exists-path" | "all-paths" as quantifier ->
   let path=unary n and exists=quantifier="exists-path" in
   let apply_unary ctor=ctor(parse_formula(unary path)) in
   (match Xml.tag path,exists with
   | "next",true->apply_unary(fun f->EX f) | "next",false->apply_unary(fun f->AX f)
   | "finally",true->apply_unary(fun f->EF f) | "finally",false->apply_unary(fun f->AF f)
   | "globally",true->apply_unary(fun f->EG f) | "globally",false->apply_unary(fun f->AG f)
   | "until",e->let a=Xml.one "before" path |> unary |> parse_formula and b=Xml.one "reach" path |> unary |> parse_formula in if e then EU(a,b) else AU(a,b)
   | name,_->fail Unsupported ("path operator "^name))
 | name->fail Unsupported ("formula "^name)
let parse_formula=parse_formula_with ~linear:false
let load_with parse_formula path =
 let ids=Hashtbl.create 32 and properties=ref [] in
 let on_start ancestors name _ =
   if ancestors=[] && name<>"property-set" then fail Invalid_input "expected property-set" in
 let keep_child parents node =
   if parents<>["property-set"] then true
   else if Xml.tag node="#text" then false else begin
     if Xml.tag node<>"property" then fail Unsupported "property-set member";
     let id=Xml.text(Xml.one "id" node) in
     if Hashtbl.mem ids id then fail Invalid_input ("duplicate property "^id);
     Hashtbl.add ids id ();
     properties:={id;formula=parse_formula(unary(Xml.one "formula" node))}::!properties;
     false
   end in
 ignore(Xml.load ~on_start ~keep_child path);
 List.rev !properties
let load=load_with parse_formula
let load_ltl=load_with (parse_formula_with ~linear:true)
let rec eval_integer_with tokens = function
 | Constant n->n | Tokens ids->tokens ids
 | Sum xs->List.fold_left(fun acc x->Z.add acc (eval_integer_with tokens x)) Z.zero xs
 | Product xs->List.fold_left(fun acc x->Z.mul acc (eval_integer_with tokens x)) Z.one xs
 | Difference(a,b)->Z.sub(eval_integer_with tokens a)(eval_integer_with tokens b)
let eval_integer net marking =
 eval_integer_with (List.fold_left(fun acc id->Z.add acc marking.(Petri.place_index net id)) Z.zero)
let atom net marking = function
 | True->true | False->false | Deadlock->Petri.successors net marking=[]
 | Fireable ids->List.exists(fun id->Petri.enabled (Petri.transition net id) marking) ids
 | Le(a,b)->Z.leq(eval_integer net marking a)(eval_integer net marking b)
 | _->invalid_arg "expected atomic formula"
let rec marking_predicate = function
 | True | False | Fireable _ | Le _->true
 | Neg f->marking_predicate f
 | And fs | Or fs->List.for_all marking_predicate fs
 | _->false

let rec fireability_predicate = function
 | True | False | Fireable _ -> true
 | Neg formula -> fireability_predicate formula
 | And formulas | Or formulas -> List.for_all fireability_predicate formulas
 | _ -> false

let rec reachability_witness predicate = function
 | EF target when predicate target -> Some (target,true)
 | AG condition when predicate condition -> Some (Neg condition,false)
 | Neg formula->Option.map(fun (target,answer)->target,not answer)
     (reachability_witness predicate formula)
 | _ -> None

let fireability_witness = reachability_witness fireability_predicate

let rec cardinality_predicate = function
 | True | False | Le _ -> true
 | Neg formula -> cardinality_predicate formula
 | And formulas | Or formulas -> List.for_all cardinality_predicate formulas
 | _ -> false

let cardinality_witness = reachability_witness cardinality_predicate

let place_lookup net =
 let index=lazy(
   let table=Hashtbl.create (Array.length net.Petri.places) in
   Array.iteri(fun i (p:Petri.place)->Hashtbl.add table p.id i)net.places;
   table) in
 fun id->match Hashtbl.find_opt (Lazy.force index) id with
 | Some i->i | None->fail Invalid_input ("unknown place "^id)

let transition_lookup net =
 let index=lazy(
   let table=Hashtbl.create (Array.length net.Petri.transitions) in
   Array.iter(fun (tr:Petri.transition)->Hashtbl.add table tr.id tr)net.transitions;
   table) in
 fun id->match Hashtbl.find_opt (Lazy.force index) id with
 | Some tr->tr | None->fail Invalid_input ("unknown transition "^id)

let concrete_predicate_with ~tokens ~fireable =
 let rec compile = function
  | True->fun _->true
  | False->fun _->false
  | Fireable ids->fireable ids
  | Le(left,right)->
    fun marking->
      let eval=eval_integer_with (tokens marking) in
      Z.leq(eval left)(eval right)
  | Neg formula->let holds=compile formula in fun marking->not(holds marking)
  | And formulas->
    let predicates=List.map compile formulas in
    fun marking->List.for_all(fun holds->holds marking)predicates
  | Or formulas->
    let predicates=List.map compile formulas in
    fun marking->List.exists(fun holds->holds marking)predicates
  | _->invalid_arg "expected a marking predicate" in
 compile

let concrete_predicate ?(check=ignore) net =
 let place=place_lookup net and transition=transition_lookup net in
 let tokens marking=List.fold_left(fun total id->Z.add total marking.(place id))Z.zero in
 let fireable ids=
   let pending=ref ids in
   let transitions=Array.init (List.length ids)(fun i->
     if i land 4095=0 then check();
     match !pending with
     | id::rest->pending:=rest;transition id
     | []->assert false) in
   fun marking->
     let rec enabled i =
       if i=Array.length transitions then false
       else begin
         if i land 4095=0 then check();
         Petri.enabled transitions.(i) marking || enabled (i+1)
       end in
     enabled 0 in
 concrete_predicate_with ~tokens ~fireable

let stable_marking_groups ~check net = function
 | None when Array.length net.Petri.places<=32 ->
   Some(List.init (Array.length net.places) (fun i->[i]))
 | None -> None
 | Some formula ->
   let lookup=place_lookup net in
   let rec collect pending groups =
     match pending with
     | [] -> Some(List.rev groups)
     | Or formulas::rest -> collect (formulas @ rest) groups
     | AG(And[Le(Tokens places,Constant a);Le(Constant b,Tokens same)])::rest
       when Z.equal a b && places=same ->
       let indices=List.map (fun place->check();lookup place) places in
       let initial=List.fold_left (fun total i->Z.add total net.places.(i).initial) Z.zero indices in
       if Z.equal initial a then collect rest (indices::groups) else None
     | _ -> None in
   collect [formula] []

(* Normalize a comparison to left - right <= 0. This also cancels repeated
   places before consulting their storage representation. *)
let linear ~check lookup left right =
 let terms=Hashtbl.create 16 and offset=ref Z.zero in
 let exception Nonlinear in
 let rec collect sign = function
  | Constant value->offset:=Z.add !offset (Z.mul sign value)
  | Tokens places->List.iter(fun id->
      check();
      let place=lookup id in
      let previous=Option.value ~default:Z.zero (Hashtbl.find_opt terms place) in
      let weight=Z.add previous sign in
      if Z.sign weight=0 then Hashtbl.remove terms place
      else Hashtbl.replace terms place weight
    )places
  | Sum expressions->List.iter(collect sign)expressions
  | Difference(a,b)->collect sign a;collect (Z.neg sign) b
  | Product _->raise Nonlinear in
 try
   collect Z.one left;collect Z.minus_one right;
   Some(!offset,Hashtbl.to_seq terms |> List.of_seq |> List.sort compare)
 with Nonlinear->None

let counter_pair (offset,terms) =
 if not(Z.equal offset Z.zero) then None else
 match terms with
 | [a,x;b,y] when Z.equal x Z.one && Z.equal y Z.minus_one->Some(a,b)
 | [a,x;b,y] when Z.equal x Z.minus_one && Z.equal y Z.one->Some(b,a)
 | _->None

let ordering_comparisons ~check net roots reduction =
 let place=place_lookup net in
 let bounds=Reduction.bounds reduction and certified=Reduction.certified reduction in
 let constants=Reduction.constants reduction and laws=Reduction.marking_sums reduction in
 let comparisons=Hashtbl.create 32 in
 let record a b =
   if Hashtbl.length comparisons<64 then begin
     match linear ~check place a b with
     | None->()
     | Some(offset,terms)->
       let offset,terms=List.fold_left(fun (offset,terms) (i,w)->
         match constants.(i) with
         | Some n->Z.add offset (Z.mul n w),terms
         | None->offset,(i,w)::terms)(offset,[])terms in
       let expression=offset,List.rev terms in
       let direct=Option.is_some(counter_pair expression) in
       let offset,terms=if direct then expression else Marking_facts.rewrite_linear ~bounds laws expression in
       let places=List.map fst terms in
       if List.length places>=2 && List.length places<=64 then begin
         let fixed=List.for_all(fun i->certified.(i))places &&
           let low,high=List.fold_left(fun (low,high) (i,w)->
             let extent=Z.mul w bounds.(i) in
             if Z.sign w<0 then Z.add low extent,high else low,Z.add high extent
           )(offset,offset)terms in
           Z.sign high<=0 || Z.sign low>0 in
         if not fixed then begin
           let weight=if direct then 4 else 1 in
           let previous=Option.value ~default:0 (Hashtbl.find_opt comparisons places) in
           Hashtbl.replace comparisons places (min 8 (previous+weight))
         end
       end
   end in
 let rec visit formula =
   check();
   match formula with
   | Le(a,b)->record a b
   | Neg x | AX x | EX x | AF x | EF x | AG x | EG x->visit x
   | And xs | Or xs->List.iter visit xs
   | AU(a,b) | EU(a,b)->visit a;visit b
   | True | False | Deadlock | Fireable _->() in
 List.iter visit roots;
 Hashtbl.to_seq comparisons |>List.of_seq |>List.sort compare

(* Translate integral marking predicates into the real relaxation of the
   state equation. Negate complete atoms only; unsupported goals are skipped. *)
let state_equation_goals ~check net =
 let open State_equation in
 let place=place_lookup net and transition=transition_lookup net in
 let exception Unsupported_goal in
 let boolean operator identity = function
   | []->identity | [term]->term | terms->application operator terms in
 let rec encode positive formula =
   check();
   match formula with
   | True->string_of_bool positive
   | False->string_of_bool(not positive)
   | Neg child->encode (not positive) child
   | And terms | Or terms->
     let conjunction=match formula with And _->positive | _->not positive in
     boolean (if conjunction then "and" else "or") (string_of_bool conjunction)
       (List.map (encode positive) terms)
   | Fireable ids->
     let guard id=
       let atoms=List.map(fun (p,w)->
         application (if positive then ">=" else "<=")
           [place_name p;number(if positive then w else Z.pred w)])(transition id).Petri.pre in
       boolean (if positive then "and" else "or") (string_of_bool positive) atoms in
     boolean (if positive then "or" else "and") (string_of_bool(not positive)) (List.map guard ids)
   | Le(a,b)->
     (match linear ~check place a b with
      | None->raise Unsupported_goal
      | Some(offset,terms)->
        let terms=List.map(fun(p,w)->application "*" [number w;place_name p])terms in
        let lhs=match terms with []->number offset | _->application "+" (number offset::terms) in
        application (if positive then "<=" else ">=") [lhs;if positive then "0" else "1"])
   | _->raise Unsupported_goal in
 fun formula->try Some(encode true formula) with Unsupported_goal->None

(* Translate only marking predicates. A missing translation discards the
   entire constraint, including when it sits below a negation. *)
let marking_constraint ~check net formula =
 let place=place_lookup net and transition=transition_lookup net in
 let nodes=ref 4096 in
 let exception Unsupported_constraint in
 let rec compile = function
   | _ when !nodes<=0->raise Unsupported_constraint
   | formula->
     check();decr nodes;
     let open Symbolic in
     match formula with
     | True->All []
     | False->Any []
     | Le(a,b)->
       (match linear ~check place a b with
        | Some(offset,terms)->At_most(Z.neg offset,terms)
        | None->raise Unsupported_constraint)
     | Neg f->Not(compile f)
     | And fs->All(List.map compile fs)
     | Or fs->Any(List.map compile fs)
     | Fireable ids->
       Any(List.map(fun id->
         let guard=(transition id).Petri.pre in
         nodes:= !nodes-1-List.length guard;
         if !nodes<0 then raise Unsupported_constraint;
         All(List.map(fun (p,n)->At_most(Z.neg n,[p,Z.minus_one]))guard))ids)
     | _->raise Unsupported_constraint in
 try Some(compile formula) with Unsupported_constraint->None

let contradictory_conjunction ~check formulas =
 let required=Hashtbl.create (List.length formulas) in
 let rec conflict formula =
   check();
   let atom,positive=match formula with Neg x->x,false | x->x,true in
   match Hashtbl.find_opt required atom with
   | Some previous->previous<>positive
   | None->
     Hashtbl.add required atom positive;
     (* AG and EG both impose their operand at the current marking. *)
     match formula with
     | False->true
     | And xs->List.exists conflict xs
     | Neg(Or xs)->List.exists(fun x->conflict(Neg x))xs
     | Neg(Neg x)->conflict x
     | AG x | EG x->conflict x
     | _->false in
 List.exists conflict formulas

let simplify_ctl ?(impossible_ag=fun _->false) ?(known=fun _->None)
    ?(eventually_everywhere=fun _->false)
    ?(canonical_fireability=false) ~check atom =
 let rec simplify formula =
   match known formula with
   | Some true->True
   | Some false->False
   | None->simplify_known formula
 and simplify_known = function
   | Neg x->(match simplify x with True->False | False->True | Neg y->y | y->Neg y)
   | And xs->combine True False (fun xs->
     if contradictory_conjunction ~check xs then False else And xs) xs
   | Or xs->combine False True (fun xs->Or xs) xs
   | EX x->(match simplify x with False->False | x->EX x)
   | AX x->(match simplify x with True->True | x->AX x)
   | EF x->unary (fun x->if eventually_everywhere x then True else EF x) x
   | AF x->unary (fun x->AF x) x
   | EG x->unary (fun x->EG x) x
   | AG x->unary (fun x->if impossible_ag x then False else AG x) x
   | EU(a,b)->until (fun a b->EU(a,b))
       (fun b->if eventually_everywhere b then True else EF b) a b
   | AU(a,b)->until (fun a b->AU(a,b)) (fun b->AF b) a b
   | Fireable ids when canonical_fireability->check();atom(Fireable(List.sort_uniq String.compare ids))
   | x->check();atom x
 and combine neutral absorbing make xs =
   let rec collect acc = function
     | []->(match List.rev acc with []->neutral | [x]->x | ys->make ys)
     | x::rest->
       let x=simplify x in
       if x=absorbing then absorbing
       else collect (if x=neutral then acc else x::acc) rest in
   collect [] xs
 and unary make x=match simplify x with (True|False) as value->value | x->make x
 and until make finally a b=match simplify b with
   | (True|False) as value->value
   | b->match simplify a with False->b | True->finally b | a->make a b in
 simplify

(* Prove an existential path from every reachable marking by checking a
   superset of its projections. A retained firing reads its entire guard
   inside the projection, so each local path lifts from any matching marking. *)
let projected_eventuality ~check (net:Petri.t) ~limits ~(laws:Marking_facts.sum list) target =
  let place=place_lookup net and transition=transition_lookup net in
  let rec integer acc = function
    | Constant _->acc
    | Tokens ids->List.fold_left(fun xs id->place id::xs)acc ids
    | Sum xs | Product xs->List.fold_left integer acc xs
    | Difference(a,b)->integer (integer acc a) b in
  let rec support acc = function
    | True | False->acc
    | Le(a,b)->integer (integer acc a) b
    | Fireable ids->List.fold_left(fun acc id->
      List.fold_left(fun acc (p,_)->p::acc)acc (transition id).Petri.pre)acc ids
    | Neg f->support acc f
    | And fs | Or fs->List.fold_left support acc fs
    | _->invalid_arg "expected a marking predicate" in
  let unique=List.sort_uniq Int.compare in
  let base=unique(support [] target) in
  let events=net.transitions in
  let active=Hashtbl.create 32 and pending=Queue.create () in
  let add scope =
    let scope=unique scope in
    if Hashtbl.length active<32 && List.length scope<=8 && not(Hashtbl.mem active scope) then begin
      let size=List.fold_left(fun size p->
        match limits p with
        | Some n when Z.sign n>=0 && Z.lt n (Z.of_int 512)->
          min 513 (size*(1+Z.to_int n))
        | _->513)1 scope in
      if size<=512 then begin
        Hashtbl.add active scope ();Queue.add scope pending
      end
    end in
  add base;
  let partners=List.fold_left(fun out (sum:Marking_facts.sum)->
    if sum.exact && List.length sum.terms<=4 &&
       List.exists(fun (p,_)->List.mem p base)sum.terms
    then List.rev_append (List.map fst sum.terms)out else out)base laws in
  add partners;
  let try_scope scope =
    let places=Array.of_list scope in
    let index=Hashtbl.create (Array.length places) in
    Array.iteri(fun i p->Hashtbl.add index p i)places;
    let project arcs=List.filter_map(fun (p,w)->Option.map(fun i->i,w)(Hashtbl.find_opt index p))arcs in
    let relevant=Array.to_list events |>List.filter(fun (tr:Petri.transition)->
      check();List.exists(fun (p,_)->Hashtbl.mem index p)tr.delta) in
    let retained=List.filter_map(fun (tr:Petri.transition)->
      let pre=project tr.pre in
      if List.length pre=List.length tr.pre then Some(pre,project tr.delta)
      else (add(List.fold_left(fun acc (p,_)->p::acc)scope tr.pre);None))relevant in
    if retained=[] then false else
    let constraints=List.filter_map(fun (sum:Marking_facts.sum)->
      check();
      match project sum.terms with
      | []->None
      | terms->Some(terms,sum.limit,sum.exact && List.length terms=List.length sum.terms))laws in
    let count=Array.length places in
    let marking=Array.make count Z.zero and markings=Dynarray.create () in
    let lookup=Hashtbl.create 64 in
    let rec enumerate i =
      check();
      if i=count then begin
        let admissible=List.for_all(fun (terms,limit,exact)->
          let n=List.fold_left(fun n (p,w)->Z.add n (Z.mul marking.(p) w))Z.zero terms in
          if exact then Z.equal n limit else Z.leq n limit)constraints in
        if admissible then begin
          let copy=Array.copy marking in
          Hashtbl.add lookup copy (Dynarray.length markings);Dynarray.add_last markings copy
        end
      end else
        for n=0 to Z.to_int(Option.get(limits places.(i))) do
          marking.(i)<-Z.of_int n;enumerate(i+1)
        done in
    enumerate 0;
    let markings=Dynarray.to_array markings in
    let predecessor=Array.make (Array.length markings) [] in
    let tokens m=List.fold_left(fun value id->Z.add value m.(Hashtbl.find index (place id)))Z.zero in
    let enabled m pre=List.for_all(fun (p,w)->Z.geq m.(p) w)pre in
    let fireable ids=
      let guards=List.map(fun id->project(transition id).Petri.pre)ids in
      fun m->List.exists(enabled m)guards in
    let holds=concrete_predicate_with ~tokens ~fireable target in
    let covered=Array.make (Array.length markings) false and ready=Queue.create () in
    let mark i=if not covered.(i) then begin covered.(i)<-true;Queue.add i ready end in
    Array.iteri(fun i m->
      check();
      if holds m then mark i else
      List.iter(fun (pre,delta)->
        if enabled m pre then begin
          let next=Array.copy m in
          List.iter(fun (p,d)->next.(p)<-Z.add next.(p) d)delta;
          match Hashtbl.find_opt lookup next with
          | Some j when i<>j->predecessor.(j)<-i::predecessor.(j)
          | _->()
        end)retained)markings;
    while not(Queue.is_empty ready) do
      check();List.iter mark predecessor.(Queue.take ready)
    done;
    Array.length covered>0 && Array.for_all Fun.id covered in
  let rec search () =
    not(Queue.is_empty pending) && (try_scope(Queue.take pending) || search ()) in
  search ()

(* These inequalities hold at every marking reachable from the original
   initial marking. They need not hold on the entire BDD encoding domain. *)
let simplify_reachable ?(ctl=false) ?(certify_monotone=false) ?(additional_sums=[]) ~check net reduction =
 let lookup=place_lookup net in
 let bounds=Reduction.bounds reduction in
 let certified=Array.map2 (||) (Reduction.certified reduction) (Reduction.invariant_bounds reduction) in
 let sums=additional_sums @ Reduction.reachable_sums reduction in
 let transition=transition_lookup net in
 let laws=Reduction.marking_sums reduction in
 let limits=Array.mapi(fun p bound->if certified.(p) then Some bound else None)bounds in
 let unit_sums=Hashtbl.create 32 in
 let until=lazy(Unix.gettimeofday()+.1.) in
 let exception Structural_budget in
 let check_structural ()=check();if Unix.gettimeofday()>=Lazy.force until then raise Structural_budget in
 let place_limit p =
   if not(ctl && certify_monotone) || limits.(p)=Some Z.zero then limits.(p) else
   let law=match Hashtbl.find_opt unit_sums p with
     | Some law->law
     | None->
       let law=try Marking_facts.nonincreasing_unit_sum ~check:check_structural net p
         with Structural_budget->None in
       Hashtbl.add unit_sums p law;law in
   match law,limits.(p) with
   | Some law,Some upper->Some(Z.min law.limit upper)
   | Some law,None->Some law.limit
   | None,upper->upper in
 let eventualities=Hashtbl.create 16 in
 let eventually_everywhere formula =
   if not(ctl && certify_monotone) || not(marking_predicate formula) then false else
   match Hashtbl.find_opt eventualities formula with
   | Some value->value
   | None->
     let answer=try
       check_structural();
       projected_eventuality ~check:check_structural net ~limits:place_limit ~laws formula
     with Structural_budget->false in
     Hashtbl.add eventualities formula answer;answer in
 let impossible=lazy(Marking_facts.guard_checker ~check ~limits laws) in
 let dead=Hashtbl.create 32 in
 Array.iteri(fun i (tr:Petri.transition)->
   if (Reduction.disabled_transitions reduction).(i) then Hashtbl.replace dead tr.id ())net.Petri.transitions;
 let incompatible=Hashtbl.create 32 in
 let deadline=Unix.gettimeofday()+.5. in
 let compared=Hashtbl.create 32 in
 let monotone offset terms =
   let key=offset,terms in
   match Hashtbl.find_opt compared key with
   | Some answer->answer
   | None when not certify_monotone || Hashtbl.length compared>=32
            || Unix.gettimeofday()>=deadline->None
   | None->
     let weights=Hashtbl.create (List.length terms) in
     let initial=List.fold_left(fun n (p,w)->
       Hashtbl.add weights p w;Z.add n (Z.mul net.Petri.places.(p).initial w))offset terms in
     let truth=Z.sign initial<=0 in
     let preserved=Array.for_all(fun (tr:Petri.transition)->
       check();
       Unix.gettimeofday()<deadline &&
       let change=List.fold_left(fun n (p,d)->
         match Hashtbl.find_opt weights p with
         | None->n
         | Some w->Z.add n (Z.mul w d))Z.zero tr.delta in
       if truth then Z.sign change<=0 else Z.sign change>=0)net.transitions in
     let answer=if preserved then Some truth else None in
     Hashtbl.add compared key answer;
     answer in
 let exclusive left right =
   let key=if compare left right<=0 then left,right else right,left in
   match Hashtbl.find_opt incompatible key with
   | Some answer->answer
   | None->
     if laws=[] || List.length left>32/max 1 (List.length right)
        || Unix.gettimeofday()>=deadline then false
     else begin
       let answer=List.for_all(fun a->List.for_all(fun b->
         let merged=Marking_facts.merge_guards (transition a).pre (transition b).pre in
         (Lazy.force impossible)merged)right)left in
       if Hashtbl.length incompatible<256 then Hashtbl.add incompatible key answer;
       answer
     end in
 let known = function
   | And terms when laws<>[]->
     let rec current acc = function
       | Fireable ids->ids::acc
       | AG f | EG f->current acc f
       | And fs->List.fold_left current acc fs
       | _->acc in
     let rec conflict = function
       | []->false
       | a::rest->List.exists(exclusive a)rest || conflict rest in
     if conflict (List.fold_left current [] terms |> List.take 8) then Some false else None
   | _->None in
 let impossible_ag = function
   | Fireable [id] when ctl->
     let tr=transition id in
     List.exists(fun (place,need)->
       certified.(place) && Z.lt (Z.add bounds.(place) (Petri.delta tr place)) need)tr.Petri.pre
   | _->false in
 let upper terms =
   let bound p=Option.value ~default:bounds.(p)(place_limit p) in
   let weights=Hashtbl.create (List.length terms) in
   let total=List.fold_left(fun total (i,weight)->
     if Z.sign weight<=0 then total else begin
       Hashtbl.add weights i weight;
       Z.add total (Z.mul weight (bound i))
     end)Z.zero terms in
   List.fold_left(fun best (places,capacity)->
     check();
     let independent,largest=Array.fold_left(fun (independent,largest) place->
       match Hashtbl.find_opt weights place with
       | None->independent,largest
       | Some weight->Z.add independent (Z.mul weight (bound place)),Z.max largest weight)
       (Z.zero,Z.zero) places in
     Z.min best (Z.add (Z.sub total independent) (Z.mul capacity largest)))total sums in
 simplify_ctl ~check ~impossible_ag ~known ~eventually_everywhere (function
   | Le(a,b) as formula->
     (match linear ~check lookup a b with
     | Some expression->
       let offset,terms=Marking_facts.rewrite_linear ~bounds laws expression in
       let proves (offset,terms) =
         if List.for_all(fun (p,w)->Z.sign w<=0 || Option.is_some(place_limit p))terms &&
            Z.sign(Z.add offset (upper terms))<=0 then Some true
         else if List.for_all(fun (p,w)->Z.sign w>=0 || Option.is_some(place_limit p))terms &&
                 Z.gt offset (upper (List.map(fun (p,w)->p,Z.neg w)terms)) then Some false
         else None in
       let proof=match proves expression with Some _ as answer->answer | None->proves(offset,terms) in
       if proof=Some true then True
       else if proof=Some false then False
       else (match monotone offset terms with Some true->True | Some false->False | None->formula)
      | _->formula)
   | Fireable ids->
     let remaining=List.filter(fun id->
       not(Hashtbl.mem dead id || List.exists(fun (place,need)->
         certified.(place) && Z.gt need bounds.(place))(transition id).Petri.pre))ids in
     if remaining=[] then False else Fireable remaining
   | formula->formula)

(* Under the solver's CTL semantics, next is existentially false and
   universally vacuous at a deadlock. All other temporal tests reduce to
   their current-state obligation there. *)
let rec at_deadlock = function
 | True | False | Le _ as atom->atom
 | Deadlock | AX _ ->True
 | Fireable _ | EX _ ->False
 | Neg x->Neg(at_deadlock x)
 | And xs->And(List.map at_deadlock xs)
 | Or xs->Or(List.map at_deadlock xs)
 | EF x | AF x | EG x | AG x | EU(_,x) | AU(_,x) -> at_deadlock x

module Make(B:Robdds.Intf.S with type var=int) = struct
 module S=Symbolic.Make(B)
 open B
 type summand = { maximum:Z.t; bits:B.t array Lazy.t }

 let group_summand model (group:Reduction.group) weights =
  (* Unlisted places and, for a group which can be empty, the empty code
     contribute zero. At most one of the listed predicates can hold. *)
  let default_possible=not group.exact || List.length weights<Array.length group.places in
  let first=if default_possible then Z.zero else snd(List.hd weights) in
  let minimum,maximum=List.fold_left(fun (low,high) (_,w)->Z.min low w,Z.max high w)
    (first,first)weights in
  let maximum=Z.sub maximum minimum in
  let bits=lazy(Array.init (Z.numbits maximum)(fun bit->
    let default=default_possible && Z.testbit (Z.neg minimum) bit in
    let differing=List.filter_map(fun (place,weight)->
      if Z.testbit (Z.sub weight minimum) bit=default then None
      else Some((S.Model.token_bits model place).(0)))weights in
    let selected=S.Arithmetic.any differing in
    if default then not' selected else selected)) in
  minimum,{maximum;bits}

 let place_summand model place weight =
  let bound=(S.Model.bounds model).(place) in
  let coefficient=Z.abs weight and negative=Z.sign weight<0 in
  let minimum=if negative then Z.mul bound weight else Z.zero in
  let maximum=Z.mul bound coefficient in
  let bits=lazy(
    let tokens=S.Model.token_bits model place in
    let normalized=
      if negative then begin
        let width=Z.numbits bound in
        let complement=Array.init width (fun i->if i<Array.length tokens then not' tokens.(i) else t) in
        S.Arithmetic.add_bits width (S.Arithmetic.constant_bits width bound) complement t
      end else tokens in
    if Z.equal coefficient Z.one then normalized
    else S.Arithmetic.multiply_bits (Z.numbits maximum) normalized coefficient) in
  minimum,{maximum;bits}

 let compile_linear model exclusive reduction (offset,terms) =
  let offset,terms=match reduction with
    | Some reduction->Marking_facts.rewrite_linear ~bounds:(S.Model.bounds model)
        (Reduction.marking_sums reduction) (offset,terms)
    | None->offset,terms in
  let total=ref offset and summands=ref [] in
  let push (minimum,term) =
    total:=Z.add !total minimum;
    if Z.sign term.maximum>0 then summands:=term::!summands in
  let grouped=Hashtbl.create 8 in
  List.iter(fun (place,weight)->
    let constant=Option.bind reduction (fun r->(Reduction.constants r).(place)) in
    match constant with
    | Some value->total:=Z.add !total (Z.mul value weight)
    | None->
      match (Lazy.force exclusive).(place) with
      | None->push(place_summand model place weight)
      | Some gi->
        let values=Option.value ~default:[] (Hashtbl.find_opt grouped gi) in
        Hashtbl.replace grouped gi ((place,weight)::values))terms;
  Hashtbl.to_seq grouped |> List.of_seq |> List.sort compare |> List.iter(fun (gi,weights)->
    let group=(Reduction.groups (Option.get reduction)).(gi) in
    push(group_summand model group (List.rev weights)));
  let maximum=List.fold_left(fun n term->Z.add n term.maximum)Z.zero !summands in
  let bits=lazy(match List.rev !summands with
    | []->[||]
    | head::tail->
      let width=Z.numbits maximum in
      List.fold_left(fun acc term->S.Arithmetic.add_bits width acc (Lazy.force term.bits) f)
        (Lazy.force head.bits)tail) in
  !total,{maximum;bits}

 let sum_compiler model =
  let reduction=S.Model.reduction model in
  let exclusive=lazy(
    let groups=Array.make (Array.length (S.Model.net model).places) None in
    Option.iter(fun r->Array.iteri(fun gi (g:Reduction.group)->
      if g.kind=Reduction.Exclusive then
        Array.iter(fun place->groups.(place)<-Some gi)g.places
    )(Reduction.groups r))reduction;
    groups) in
  compile_linear model exclusive reduction

 let upper_bounds ?(on_result=fun _ _->()) ~check model reached queries =
  let lookup=place_lookup (S.Model.net model) in
  let compile=sum_compiler model in
  let empty=equals f reached in
  List.map(fun (id,places)->
    let expression=Option.get (linear ~check lookup (Tokens places) (Constant Z.zero)) in
    let maximum=if empty then Z.zero else begin
      let offset,sum=compile expression in
      let bits=Lazy.force sum.bits in
      let candidates=ref reached and value=ref offset in
      (* Keep the states matching the best prefix found so far. A bit
         can be set only if the same states can realize that prefix. *)
      for bit=Array.length bits-1 downto 0 do
        check();
        let with_bit= !candidates &&& bits.(bit) in
        if not(equals f with_bit) then begin
          candidates:=with_bit;
          value:=Z.add !value (Z.shift_left Z.one bit)
        end
      done;
      !value
    end in
    on_result id maximum;
    id,maximum)queries

 let state_predicate =
   let rec formula = function
     | True|False|Fireable _|Le _->true
     | Neg f->formula f
     | And fs|Or fs->List.for_all formula fs
     | Deadlock|EX _|AX _|EF _|AF _|EG _|AG _|EU _|AU _->false in
   formula

 let rec places_in_integer = function
   | Constant _->[] | Tokens ids->ids | Sum xs|Product xs->List.concat_map places_in_integer xs
   | Difference(a,b)->places_in_integer a @ places_in_integer b

 let rec atoms_in_state_formula = function
   | True|False->[],[] | Fireable ids->[],ids | Le(a,b)->places_in_integer a @ places_in_integer b,[]
   | Neg f->atoms_in_state_formula f
   | And fs|Or fs->List.fold_left(fun(places,transitions) f->
       let p,t=atoms_in_state_formula f in p@places,t@transitions)([],[])fs
   | Deadlock|EX _|AX _|EF _|AF _|EG _|AG _|EU _|AU _->invalid_arg "not a state predicate"

 let evaluate ?events ~check model reached formula =
  let dead=lazy(S.Image.deadlocks ~check model reached) in
  (* EX has no successor at a deadlock; AX is vacuously true.
     Strong eventuality/until still require progress before their target. *)
  let pre_with selected states=(match selected with
    | None->S.Image.pre ~check model states
    | Some events->S.Arithmetic.any(Array.to_list(Array.map(fun event->S.Image.preimage model event states)events))) &&& reached in
  let pre states=pre_with events states in
  let neg states=reached &&& not' states in
  let ax states=neg(pre(neg states)) in
  let strong_ax states=neg(Lazy.force dead) &&& ax states in
  let fix init step=let rec loop old=check();let next=step old in if equals old next then next else loop next in loop init in
  let lookup=place_lookup (S.Model.net model) in
  let compile=sum_compiler model in
  (* For existential reachability subformulas, transitions that cannot change
     any predicate in the formula's dependency cone only add stuttering steps.
     Removing those steps preserves EF/EU truth.  The closed cone also pulls in
     every guard and update that can affect a selected transition. *)
  let net=S.Model.net model in
  let dependency_support=Array.init(Array.length net.places)(fun i->[i]) in
  let dependencies=Dependency.make ~check ~net ~place_support:dependency_support
      ~place_variables:dependency_support () in
  let all_events=S.Model.events model in
  let coi_cache=Hashtbl.create 16 in
  let reachability_events formula =
    if not(state_predicate formula) then None else
    let places,transition_ids=atoms_in_state_formula formula in
    let seed_places=List.map lookup places in
    let seed_transitions=List.map(fun id->
      ignore(Petri.transition net id);
      let found=ref None in Array.iteri(fun i (tr:Petri.transition)->if tr.id=id then found:=Some i)net.transitions;
      Option.get !found)transition_ids in
    let key=List.sort_uniq Int.compare seed_places,List.sort_uniq Int.compare seed_transitions in
    match Hashtbl.find_opt coi_cache key with
    | Some selected->selected
    | None->
      let cone=Dependency.cone_prefix ~check ~layers:(Array.length net.places+1)
          ~seed_places ~seed_transitions dependencies in
      let indices=Dependency.cone_transitions cone in
      let base=Option.fold ~none:all_events ~some:(fun selected->selected)events in
      let allowed=Hashtbl.create(List.length indices) in
      List.iter(fun i->Hashtbl.replace allowed (Dependency.transition dependencies i).id ())indices;
      let selected=Array.of_list(Array.to_list base |> List.filter(fun event->Hashtbl.mem allowed(S.Model.event_id event))) in
      (* A nearly global cone costs more to prepare than it can save. *)
      let result=if Array.length selected*5 >= Array.length base*4 then None else Some selected in
      Hashtbl.add coi_cache key result;
      result in
  let reach_pre formula states = match reachability_events formula with
    | None->pre states
    | Some selected->pre_with (Some selected) states in
  let atom formula=match formula with
   | True->reached | False->f | Deadlock->Lazy.force dead
   | Fireable ids->
     let guards=List.map(fun id->
       ignore(Petri.transition (S.Model.net model) id);
       match Array.find_opt(fun (e:S.event)->S.Model.event_id e=id)(S.Model.events model) with
       | Some e->S.Model.event_guard e | None->Status.fail Internal_error "missing transition event")ids in
     reached &&& S.Arithmetic.any guards
   | Le(left,right)->begin
     match linear ~check lookup left right with
     | Some expression->
       (match counter_pair expression with
        | Some(left,right)->
          reached &&& S.Arithmetic.compare_unsigned ~check (S.Model.token_bits model left) (S.Model.token_bits model right)
        | None->
          let offset,sum=compile expression in
          let limit=Z.neg offset in
          if Z.sign limit<0 then f
          else if Z.geq limit sum.maximum then reached
          else reached &&& S.Arithmetic.bits_le (Lazy.force sum.bits) limit)
     | None->
       let nodes=ref [] in
       iter(fun bindings->check();let marking=S.Model.decode model (fun v->List.assoc v bindings) in
         if atom (S.Model.net model) marking formula then nodes:=S.Model.marking model marking::!nodes) (S.Model.vars model) reached;
       S.Arithmetic.any !nodes
     end
   | _->invalid_arg "expected atomic formula" in
  let rec evaluate = function
  | (True|False|Deadlock|Fireable _|Le _) as f->atom f
  | Neg f->neg(evaluate f) | And fs->S.Arithmetic.all(List.map evaluate fs) &&& reached
  | Or fs->S.Arithmetic.any(List.map evaluate fs)
  | EX f->pre(evaluate f) | AX f->ax(evaluate f)
  | EF f->let p=evaluate f in fix p (fun z->p ||| reach_pre f z)
  | AF f->let p=evaluate f in fix p (fun z->p ||| strong_ax z)
  | EG f->let p=evaluate f in fix reached (fun z->p &&& (pre z ||| Lazy.force dead))
  | AG f->let p=evaluate f in fix reached (fun z->p &&& (ax z ||| Lazy.force dead))
  | EU(left,right)->let a=evaluate left and b=evaluate right in
      let predecessors=match reachability_events (And[left;right]) with
        | None->pre | Some selected->pre_with (Some selected) in
      fix b (fun z->b ||| (a &&& predecessors z))
  | AU(a,b)->let a=evaluate a and b=evaluate b in fix b (fun z->b ||| (a &&& strong_ax z)) in
  evaluate formula

 (* The set passed here is the full reachable set from the initial marking.
    One intersection decides top-level eventuality and invariance there. *)
 let holds_initial ~check model reached formula =
   let intersects a b=not(equals f (a &&& b)) in
   match formula with
   | EF target->not(equals f (evaluate ~check model reached target))
   | AG condition->equals reached (evaluate ~check model reached condition)
   | _->intersects (S.Model.initial model) (evaluate ~check model reached formula)

 (* On a complete reachable set, AG EF target is equivalent to saying that
    every reached marking belongs to EF target. Avoid the outer AG fixed point
    for each transition in the MCC Liveness examination. *)
 let all_liveness_targets ~check model reached targets =
   List.for_all(fun ids->
     check();
     let can_reach=evaluate ~check model reached (EF(Fireable ids)) in
     equals reached can_reach)targets

 (* The reachable set is transition-closed and contains the initial states.
    Evaluating CTL over the complete valid domain therefore gives the same
    truth value at the initial states, while allowing backward fixed points
    to avoid constructing the forward reachability closure. *)
 type domain_cache = {
   model : S.model;
   sets : (formula,B.t) Hashtbl.t;
   preimages : (formula, B.t option * B.t * S.preimage_progress) Hashtbl.t;
   fixedpoints : (formula, int * B.t) Hashtbl.t;
   mutable hits : int;
 }
 let create_domain_cache model = {model;sets=Hashtbl.create 32;preimages=Hashtbl.create 4;
   fixedpoints=Hashtbl.create 16;hits=0}
 let clear_domain_cache cache =
   Hashtbl.clear cache.sets;Hashtbl.clear cache.preimages;Hashtbl.clear cache.fixedpoints
 let domain_cache_hits cache = cache.hits

 let holds_initial_from_domain ?cache ?and_exists_bounded ?(on_fixedpoint=(fun _ _ _->())) ~check model formula =
   let universe=S.Model.domain model in
   let deadlocks=lazy(S.Image.deadlocks ~check model universe) in
   let decided demand states = equals f (demand &&& not' states) in
   let refuted demand states = equals f (demand &&& states) in
   let cache=match cache with
     | None->create_domain_cache model
     | Some cache when cache.model==model->cache
     | Some _->invalid_arg "CTL cache belongs to another symbolic model" in
   let pre key ?source states =
     let cursor,saved=match Hashtbl.find_opt cache.preimages key with
       | Some(guard,key,cursor) when Option.equal equals guard source && equals key states->cursor,true
       | previous->
         let cursor=S.Image.start_preimage ?source ?and_exists_bounded model states in
         let saved=Option.is_none previous in
         if saved then begin
           if Hashtbl.length cache.preimages>=4 then Hashtbl.clear cache.preimages;
           Hashtbl.replace cache.preimages key (source,states,cursor)
         end;
         cursor,saved in
     let result=S.Image.resume_preimage ~check cursor in
     if saved then Hashtbl.remove cache.preimages key;
     result in
   let remember formula states =
     (* A root for a restricted demand is only reusable after convergence.
        Computing with the whole domain is also sufficient. *)
     if Hashtbl.length cache.sets>=64 then Hashtbl.clear cache.sets;
     Hashtbl.replace cache.sets formula states in
   (* The iterates depend on the subformula and model, while demand only
      controls early termination. Retain the last full iteration on a slice. *)
   let fixedpoint key operator demand ~growing initial step complete =
     let iteration,states=match Hashtbl.find_opt cache.fixedpoints key with
       | None->0,initial
       | Some (iteration,states)->
         on_fixedpoint operator iteration "resumed";iteration,states in
     let finish iteration resolution result =
       Hashtbl.remove cache.fixedpoints key;
       on_fixedpoint operator iteration resolution;
       result in
     let rec loop iteration states =
       check();
       if growing && decided demand states then finish iteration "demand_satisfied" demand
       else if not growing && refuted demand states then finish iteration "demand_refuted" f
       else begin
         if Hashtbl.length cache.fixedpoints<16 || Hashtbl.mem cache.fixedpoints key then
           Hashtbl.replace cache.fixedpoints key (iteration,states);
         if iteration mod 16=0 then on_fixedpoint operator iteration "running";
         let next=step states in
         if equals states next then begin
           complete states;
           finish iteration "stable" (demand &&& states)
         end
         else loop (iteration+1) next
       end
     in loop iteration states in
   let rec satisfying demand formula =
     check();
     if equals demand f then f else
     match Hashtbl.find_opt cache.sets formula with
     | Some states->cache.hits<-cache.hits+1;demand &&& states
     | None->
       let states=compute demand formula in
       if equals demand universe then remember formula states;
       states
   and compute demand formula =
     match formula with
     | True->demand | False->f
     | (Deadlock|Fireable _|Le _) as atom->
       let states=evaluate ~check model universe atom in
       remember formula states;
       demand &&& states
     | Neg sub->demand &&& not'(satisfying demand sub)
     | And parts->List.fold_left satisfying demand parts
     | Or parts->List.fold_left(fun found sub->
         found ||| satisfying (demand &&& not' found) sub)f parts
     | EX sub->demand &&& pre formula ~source:demand (satisfying (S.Image.post ~check model demand) sub)
     | AX False->S.Image.deadlocks ~check model demand
     | AX sub->
       let successors=S.Image.post ~check model demand in
       let failures=successors &&& not'(satisfying successors sub) in
       demand &&& not'(pre formula ~source:demand failures)
     | EF sub ->
       let target=satisfying universe sub in
       fixedpoint formula "EF" demand ~growing:true target (fun states->target ||| pre formula states)
         (remember formula)
     | AF sub ->
       let target=satisfying universe sub in
       fixedpoint formula "AF" demand ~growing:true target
         (fun states->target ||| demand_strong_ax formula universe states)
         (remember formula)
     | EG sub ->
       let allowed=satisfying universe sub in
       fixedpoint formula "EG" demand ~growing:false universe (fun states->
         allowed &&& (pre formula states ||| Lazy.force deadlocks)) (remember formula)
     | AG sub when state_predicate sub ->
       let violation=satisfying universe (Neg sub) in
       let refuted=fixedpoint formula "AG" demand ~growing:true violation (fun states->
         violation ||| pre formula states)
         (fun states->remember formula (universe &&& not' states)) in
       demand &&& not' refuted
     | AG sub ->
       let allowed=satisfying universe sub in
       fixedpoint formula "AG" demand ~growing:false universe (fun states->
         let failures=universe &&& not' states in
         let ax=universe &&& not'(pre formula ~source:universe failures) in
         allowed &&& (ax ||| Lazy.force deadlocks)) (remember formula)
     | EU(left,right) ->
       let allowed=satisfying universe left and target=satisfying universe right in
       fixedpoint formula "EU" demand ~growing:true target (fun states->target ||| (allowed &&& pre formula states))
         (remember formula)
     | AU(left,right) ->
       let allowed=satisfying universe left and target=satisfying universe right in
       fixedpoint formula "AU" demand ~growing:true target
         (fun states->target ||| (allowed &&& demand_strong_ax formula universe states))
         (remember formula)
   and demand_strong_ax formula source states =
     let failures=universe &&& not' states in
     let dead=if equals source universe then Lazy.force deadlocks else S.Image.deadlocks ~check model source in
     source &&& not' dead &&& not'(pre formula ~source failures) in
   not(equals f (satisfying (S.Model.initial model) formula))

 (* CEGAR over an under-approximation made only of concrete transitions.
    Positive answers are therefore witnessed by real executions. A negative
    answer is returned only after the backwards dependency cone is closed. *)
 type coi_progress = {
   mutable region : B.t;
   mutable predecessor : S.preimage_progress option;
   mutable stable : bool;
 }
 type coi_cache = {
   coi_model : S.model;
   attempts : (formula * int list,coi_progress) Hashtbl.t;
 }
 let create_coi_cache model = {coi_model=model;attempts=Hashtbl.create 4}
 let clear_coi_cache cache = Hashtbl.clear cache.attempts
 let holds_initial_coi ?cache ~check model = function
   | EF target when state_predicate target ->
     let cache=match cache with
       | None->create_coi_cache model
       | Some cache when cache.coi_model==model->cache
       | Some _->invalid_arg "COI cache belongs to another symbolic model" in
     let net=S.Model.net model in
     let lookup=place_lookup net in
     let place_ids,transition_ids=atoms_in_state_formula target in
     let seed_places=List.map(fun id->check();lookup id)place_ids in
     let seed_transitions=List.map(fun id->check();
       let _=Petri.transition net id in
       let found=ref None in Array.iteri(fun i (tr:Petri.transition)->if tr.id=id then found:=Some i)net.transitions;
       Option.get !found)transition_ids in
     let support=Array.init(Array.length net.places)(fun i->[i]) in
     let dependencies=Dependency.make ~check ~net ~place_support:support ~place_variables:support () in
     let events=S.Model.events model in
     let universe=S.Model.domain model in
     let selected_events indices=
       let ids=Hashtbl.create(List.length indices) in
       List.iter(fun i->Hashtbl.replace ids (Dependency.transition dependencies i).id ())indices;
       Array.of_list(Array.to_list events |> List.filter(fun (event:S.event)->Hashtbl.mem ids(S.Model.event_id event))) in
     let try_indices indices=
       let indices=List.sort_uniq Int.compare indices in
       let selected=selected_events indices in
       let key=target,indices in
       let state=match Hashtbl.find_opt cache.attempts key with
         | Some state->state
         | None->
           let region=evaluate ~check model universe target in
           let state={region;predecessor=None;stable=false} in
           if Hashtbl.length cache.attempts>=16 then Hashtbl.clear cache.attempts;
           Hashtbl.add cache.attempts key state;state in
       let rec close ()=
         check();
         if not(equals f (S.Model.initial model &&& state.region)) then true
         else if state.stable then false
         else begin
           let cursor=match state.predecessor with
             | Some cursor->cursor
             | None->
               let cursor=S.Image.start_preimage ~events:selected model state.region in
               state.predecessor<-Some cursor;cursor in
           let predecessors=S.Image.resume_preimage ~check cursor in
           let next=state.region ||| predecessors in
           (* Publish only a full iteration. Until then the cursor and region
              describe the same source, including after native cancellation. *)
           state.stable<-equals next state.region;
           state.region<-next;
           state.predecessor<-None;
           close ()
         end in
       close () in
     (* POR probes close a seed under static read/write conflicts. They are
        used only to discover concrete positive paths; failure always refines. *)
     let writers=Array.to_list(Array.mapi(fun i (transition:Dependency.transition)->
       if List.exists(fun place->List.mem place seed_places)transition.write_places then Some i else None)
       (Array.init(Array.length net.transitions)(Dependency.transition dependencies))) |> List.filter_map Fun.id in
     let por_seeds=List.sort_uniq Int.compare(seed_transitions @ writers) |> fun xs->
       List.filteri(fun i _->i<8)xs in
     let por_probes=ref 0 in
     let por_probe=List.find_map(fun seed->
       check();
       let ample=Dependency.ample_set dependencies seed in
       if List.length ample>=Array.length net.transitions then None
       else begin incr por_probes; if try_indices ample then Some ample else None end)por_seeds in
     let max_layers=Array.length net.places+1 in
     let result=match por_probe with
       | Some indices->Some(true,`Assoc["strategy",`String "por-ample-concrete-witness";
           "por_probes",`Int !por_probes;"selected_transitions",`Int(List.length indices);
           "positive_path_is_concrete",`Bool true])
       | None->
         let direct=Dependency.cone_prefix ~check ~layers:1 ~seed_places ~seed_transitions dependencies in
         let direct_holds=try_indices(Dependency.cone_transitions direct) in
         if direct_holds then Some(true,`Assoc["strategy",`String "coi-cegar-direct-witness";
           "layers",`Int(Dependency.cone_layers direct);
           "cone_transitions",`Int(List.length(Dependency.cone_transitions direct));
           "positive_path_is_concrete",`Bool true])
         else if Dependency.cone_complete direct then Some(false,`Assoc["strategy",`String "coi-closed-cone";
           "layers",`Int(Dependency.cone_layers direct);"cone_places",`Int(List.length(Dependency.cone_places direct));
           "cone_transitions",`Int(List.length(Dependency.cone_transitions direct));"cone_complete",`Bool true])
         else begin
           check();
           let cone=Dependency.cone_prefix ~check ~layers:max_layers ~seed_places ~seed_transitions dependencies in
           let holds=try_indices(Dependency.cone_transitions cone) in
           if holds then Some(true,`Assoc["strategy",`String "coi-cegar-refined-witness";
             "layers",`Int(Dependency.cone_layers cone);"cone_places",`Int(List.length(Dependency.cone_places cone));
             "cone_transitions",`Int(List.length(Dependency.cone_transitions cone));"positive_path_is_concrete",`Bool true])
           else if Dependency.cone_complete cone then Some(false,`Assoc["strategy",`String "coi-cegar-closed-cone";
             "layers",`Int(Dependency.cone_layers cone);"cone_places",`Int(List.length(Dependency.cone_places cone));
             "cone_transitions",`Int(List.length(Dependency.cone_transitions cone));"cone_complete",`Bool true])
           else None
         end in
     result
   | _->None
end

let validator net =
 let lookup=place_lookup net and transition=transition_lookup net in
 let rec integer = function
  | Constant _->()
  | Tokens ids->List.iter(fun id->ignore(lookup id))ids
  | Sum xs | Product xs->List.iter integer xs
  | Difference(a,b)->integer a;integer b in
 let rec formula = function
  | True | False | Deadlock->()
  | Fireable ids->List.iter(fun id->ignore(transition id))ids
  | Le(a,b)->integer a;integer b
  | Neg f | EX f | AX f | EF f | AF f | EG f | AG f->formula f
  | And fs | Or fs->List.iter formula fs
  | EU(a,b) | AU(a,b)->formula a;formula b in
 formula

let validate net formula = validator net formula

(* Pointwise fixation is conservative for sums and disjunctions, but works
   for every formula and for both P/T and unfolded properties. A named
   transition is fixed by fixing the endpoints of its incidence. *)
let observed_places ~check ?properties ?generic_formula (net:Petri.t) exam =
  let places=Hashtbl.create 16 and transitions=Hashtbl.create 16 in
  let place id=Hashtbl.replace places id () in
  let transition id=Hashtbl.replace transitions id () in
  let rec integer = function
    | Constant _->()
    | Tokens ids->List.iter place ids
    | Sum xs | Product xs->List.iter integer xs
    | Difference(a,b)->integer a;integer b in
  let rec formula f =
    check();
    match f with
    | True | False | Deadlock->()
    | Fireable ids->List.iter transition ids
    | Le(a,b)->integer a;integer b
    | Neg x | EX x | AX x | EF x | AF x | EG x | AG x->formula x
    | And xs | Or xs->List.iter formula xs
    | EU(a,b) | AU(a,b)->formula a;formula b in
  Option.iter formula generic_formula;
  if List.mem exam ["UpperBounds";"ReachabilityCardinality";"ReachabilityFireability";
                    "CTLCardinality";"CTLFireability";"LTLCardinality";"LTLFireability"]
  then Option.iter(fun path->
    let keep_child _ node =
      check();
      match Xml.tag node with
      | "place"->place(Xml.text node);false
      | "transition"->transition(Xml.text node);false
      | "#text"->true
      | _->false in
    ignore(Xml.load ~keep_child path)
  )properties;
  let fixed=Array.map(fun (p:Petri.place)->Hashtbl.mem places p.id)net.places in
  if Hashtbl.length transitions>0 then
    Array.iter(fun (tr:Petri.transition)->
      check();
      if Hashtbl.mem transitions tr.id then
        List.iter(fun p->fixed.(p)<-true)(Petri.Arcs.touched tr)
    )net.transitions;
  fixed

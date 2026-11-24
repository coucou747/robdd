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
let rec parse_formula n = match Xml.tag n with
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
let load path =
 let root=Xml.load path in
 if Xml.tag root<>"property-set" then fail Invalid_input "expected property-set";
 let ids=Hashtbl.create 32 in
 List.map(fun node->
   if Xml.tag node<>"property" then fail Unsupported "property-set member";
   let id=Xml.text(Xml.one "id" node) in
   if Hashtbl.mem ids id then fail Invalid_input ("duplicate property "^id);
   Hashtbl.add ids id (); {id;formula=parse_formula(unary(Xml.one "formula" node))}) (children root)
let rec eval_integer net marking = function
 | Constant n->n | Tokens ids->List.fold_left(fun acc id->Z.add acc marking.(Petri.place_index net id)) Z.zero ids
 | Sum xs->List.fold_left(fun acc x->Z.add acc (eval_integer net marking x)) Z.zero xs
 | Product xs->List.fold_left(fun acc x->Z.mul acc (eval_integer net marking x)) Z.one xs
 | Difference(a,b)->Z.sub(eval_integer net marking a)(eval_integer net marking b)
let atom net marking = function
 | True->true | False->false | Deadlock->Petri.successors net marking=[]
 | Fireable ids->List.exists(fun id->Petri.enabled (Petri.transition net id) marking) ids
 | Le(a,b)->Z.leq(eval_integer net marking a)(eval_integer net marking b)
 | _->invalid_arg "expected atomic formula"
let rec fireability_predicate = function
 | True | False | Fireable _ -> true
 | Neg formula -> fireability_predicate formula
 | And formulas | Or formulas -> List.for_all fireability_predicate formulas
 | _ -> false

let fireability_witness = function
 | EF target when fireability_predicate target -> Some (target,true)
 | AG condition when fireability_predicate condition -> Some (Neg condition,false)
 | _ -> None

module Make(B:Robdds.Intf.S with type var=int) = struct
 module S=Symbolic.Make(B)
 open B
 let evaluate ~check model reached formula =
  let dead=lazy(S.deadlocks ~check model reached) in
  (* EX has no successor at a deadlock; AX is vacuously true.
     Strong eventuality/until still require progress before their target. *)
  let pre states=S.pre model states &&& reached in
  let neg states=reached &&& not' states in
  let ax states=neg(pre(neg states)) in
  let strong_ax states=neg(Lazy.force dead) &&& ax states in
  let fix init step=let rec loop old=check();let next=step old in if equals old next then next else loop next in loop init in
  let sums=Hashtbl.create 16 in
  let sum_bits ids = match Hashtbl.find_opt sums ids with
   | Some bits->bits
   | None->
     let token_bits id=S.token_bits model (Petri.place_index model.net id) in
     let maximum=List.fold_left(fun n id->let i=Petri.place_index model.net id in
       Z.add n (match model.reduction with None->model.config.bound | Some r->r.bounds.(i)))Z.zero ids in
     let width=max 1(Z.numbits maximum) in
     let bits=List.fold_left(fun sum id->
       let term=token_bits id and carry=ref f in
       Array.init width(fun bit->
         let a=sum.(bit) and b=if bit<Array.length term then term.(bit) else f in
         let result=S.eq (S.eq a b) !carry in
         carry:=(a &&& b) ||| (!carry &&& (a ||| b));result)
     )(Array.make width f)ids in
     Hashtbl.add sums ids bits;bits in
  let sum_le ids constant =
    let bits=sum_bits ids in
    if Z.sign constant<0 then f
    else if Z.numbits constant>Array.length bits then reached
    else begin
      let less=ref f and equal=ref t in
      for i=Array.length bits-1 downto 0 do
        if Z.testbit constant i then less:= !less ||| (!equal &&& not' bits.(i));
        equal:= !equal &&& (if Z.testbit constant i then bits.(i) else not' bits.(i))
      done;
      reached &&& (!less ||| !equal)
    end in
  let atom formula=match formula with
   | True->reached | False->f | Deadlock->Lazy.force dead
   | Fireable ids->
     let guards=List.map(fun id->
       ignore(Petri.transition model.net id);
       match Array.find_opt(fun (e:S.event)->e.id=id)model.events with
       | Some e->e.guard | None->Status.fail Internal_error "missing transition event")ids in
     reached &&& S.any guards
   | Le(Tokens ids,Constant constant)->sum_le ids constant
   | Le(Constant constant,Tokens ids)->neg(sum_le ids (Z.pred constant))
   | Le(Constant a,Constant b)->if Z.leq a b then reached else f
   | _->
     let nodes=ref [] in
     iter(fun bindings->check();let marking=S.decode model (fun v->List.assoc v bindings) in
       if atom model.S.net marking formula then nodes:=S.marking model marking::!nodes) model.vars reached;
     S.any !nodes in
  let rec evaluate = function
  | (True|False|Deadlock|Fireable _|Le _) as f->atom f
  | Neg f->neg(evaluate f) | And fs->S.all(List.map evaluate fs) &&& reached
  | Or fs->S.any(List.map evaluate fs)
  | EX f->pre(evaluate f) | AX f->ax(evaluate f)
  | EF f->let p=evaluate f in fix p (fun z->p ||| pre z)
  | AF f->let p=evaluate f in fix p (fun z->p ||| strong_ax z)
  | EG f->let p=evaluate f in fix reached (fun z->p &&& (pre z ||| Lazy.force dead))
  | AG f->let p=evaluate f in fix reached (fun z->p &&& (ax z ||| Lazy.force dead))
  | EU(a,b)->let a=evaluate a and b=evaluate b in fix b (fun z->b ||| (a &&& pre z))
  | AU(a,b)->let a=evaluate a and b=evaluate b in fix b (fun z->b ||| (a &&& strong_ax z)) in
  evaluate formula

 (* The set passed here is the full reachable set from the initial marking.
    One intersection decides top-level eventuality and invariance there. *)
 let holds_initial ~check model reached formula =
   let intersects a b=not(equals f (a &&& b)) in
   match formula with
   | EF target->not(equals f (evaluate ~check model reached target))
   | AG condition->equals reached (evaluate ~check model reached condition)
   | _->intersects model.S.initial (evaluate ~check model reached formula)
end

let rec validate_integer net = function
 | Constant _->()
 | Tokens ids->List.iter(fun id->ignore(Petri.place_index net id))ids
 | Sum xs | Product xs->List.iter(validate_integer net)xs
 | Difference(a,b)->validate_integer net a;validate_integer net b
let rec validate net = function
 | True | False | Deadlock->()
 | Fireable ids->List.iter(fun id->ignore(Petri.transition net id))ids
 | Le(a,b)->validate_integer net a;validate_integer net b
 | Neg f | EX f | AX f | EF f | AF f | EG f | AG f->validate net f
 | And fs | Or fs->List.iter(validate net)fs
 | EU(a,b) | AU(a,b)->validate net a;validate net b

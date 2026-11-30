open Model

module type Xml = sig
  type t
  val tag : t -> string
  val attr : string -> t -> string
  val elements : t -> t list
  val one : string -> t -> t
  val optional : string -> t -> t option
end

module Make (X : Xml) = struct
  let only node =
    match X.elements node with [child]->child | _->unsupported ("expected one child in "^X.tag node)

  let rec unwrap node =
    match X.tag node with "subterm" | "structure"->unwrap(only node) | _->node

  let named tag node = List.filter(fun n->X.tag n=tag)(X.elements node)
  let id = X.attr "id"

  let validate_children allowed node =
    List.iter(fun child->
        let tag=X.tag child in
        if not(List.mem tag allowed) then
          unsupported ("unsupported "^tag^" in "^X.tag node))(X.elements node)

  let insert table key value =
    if key="" || Hashtbl.mem table key then unsupported ("duplicate or empty identifier "^key);
    Hashtbl.add table key value

  let lookup table key =
    match Hashtbl.find_opt table key with Some v->v | None->unsupported ("unknown identifier "^key)

  let integer attribute node =
    try Z.of_string (X.attr attribute node)
    with Invalid_argument _->unsupported ("invalid integer attribute "^attribute)

  let range name node =
    let start=integer "start" node and finish=integer "end" node in
    let size=Z.succ(Z.sub finish start) in
    if Z.sign size<=0 || not(Z.fits_int size) then unsupported "invalid finite integer interval";
    {name;size=Z.to_int size;domain=Range(start,finish)}

  let rec same a b =
    match a.domain,b.domain with
    | Dot,Dot->true
    | Enumeration _,Enumeration _->a.name=b.name
    | Range(l,h),Range(l',h')->Z.equal l l' && Z.equal h h'
    | Product fields,Product other->
      Array.length fields=Array.length other && Array.for_all2 same fields other
    | _->false

  let require_same expected actual =
    if not(same expected actual) then
      unsupported ("expected domain "^expected.name^", found "^actual.name)

  let parse ~check root =
    validate_children ["net"] root;
    let net=X.one "net" root in
    if X.tag root<>"pnml" || X.attr "type" net<>"http://www.pnml.org/version-2009/grammar/symmetricnet" then
      unsupported "expected a symmetric PNML network";
    validate_children ["page";"name";"declaration";"toolspecific"] net;
    let declarations=X.one "declaration" net |> X.one "structure" |> X.one "declarations" in
    let definitions=Hashtbl.create 16 and sorts=Hashtbl.create 16 and constants=Hashtbl.create 128 in
    let standard_dot={name="dot";size=1;domain=Dot} in
    List.iter(fun n->insert definitions (id n) (only n))(named "namedsort" declarations);
    let visiting=Hashtbl.create 16 in
    let rec sort name =
      match Hashtbl.find_opt sorts name with
      | Some domain->domain
      | None->
        if Hashtbl.mem visiting name then unsupported ("cyclic product declaration "^name);
        check();
        let declaration=lookup definitions name in
        Hashtbl.add visiting name ();
        let domain=match X.tag declaration with
          | "dot"->{standard_dot with name}
          | "finiteintrange"->range name declaration
          | ("finiteenumeration" | "cyclicenumeration") as kind->
            let values=X.elements declaration in
            if values=[] || not(List.for_all(fun n->X.tag n="feconstant")values) then
              unsupported ("invalid enumeration "^name);
            let domain={name;size=List.length values;domain=Enumeration(kind="cyclicenumeration")} in
            List.iteri(fun rank value->insert constants (id value) ({sort=domain;value=Constant rank}))values;
            domain
          | "productsort"->
            let fields=Array.of_list(List.map sort_ref (X.elements declaration)) in
            if Array.length fields=0 then unsupported "empty product";
            {name;size=product(Array.map(fun s->s.size)fields);domain=Product fields}
          | kind->unsupported ("unsupported domain "^kind) in
        Hashtbl.remove visiting name;
        Hashtbl.add sorts name domain;
        domain
    and sort_ref node =
      if X.tag node<>"usersort" then unsupported "expected a named sort";
      sort(X.attr "declaration" node) in
    List.iter(fun n->ignore(sort(id n)))(named "namedsort" declarations);
    List.iter(fun partition->
        let base=sort_ref (X.one "usersort" partition) in
        let seen=ref Int_set.empty in
        List.iter(fun element->
            let ranks=List.map(fun node->
                if X.tag node<>"useroperator" then unsupported "invalid partition element";
                let member=(lookup constants (X.attr "declaration" node):expression) in
                require_same base member.sort;
                match member.value with
                | Constant rank when not(Int_set.mem rank !seen)->seen:=Int_set.add rank !seen;rank
                | _->unsupported "overlapping partition elements")(X.elements element) in
            insert constants (id element) {sort=base;value=Subset ranks})
          (named "partitionelement" partition))
      (named "partition" declarations);
    List.iter(fun declaration->
        match X.tag declaration with
        | "namedsort" | "variabledecl" | "partition"->()
        | tag->unsupported ("unsupported declaration "^tag))(X.elements declarations);
    let var_ids=Hashtbl.create 16 in
    let variables=Array.of_list(List.mapi(fun i n->
        insert var_ids (id n) i;sort_ref (only n))(named "variabledecl" declarations)) in
    let rec expression ?expected node : expression =
      let node=unwrap node in
      let expr=match X.tag node with
        | "variable"->
          let index=lookup var_ids (X.attr "refvariable" node) in
          {sort=variables.(index);value=Variable index}
        | "useroperator"->lookup constants (X.attr "declaration" node)
        | "dotconstant"->{sort=standard_dot;value=Constant 0}
        | "finiteintrangeconstant"->
          let n=integer "value" node in
          let domain=match expected with Some s->s | None->range "" (only node) in
          (match domain.domain with
           | Range(start,finish) when Z.leq start n && Z.leq n finish->
             {sort=domain;value=Constant(Z.to_int(Z.sub n start))}
           | _->unsupported "integer constant outside its domain")
        | ("successor" | "predecessor") as op->
          let arg=expression ?expected (only node) in
          (match arg.sort.domain with
           | Enumeration _ | Range _->{sort=arg.sort;value=Shift(arg,if op="successor" then 1 else -1)}
           | _->unsupported "a color shift requires an enumeration or a finite integer range")
        | "all"->{sort=sort_ref (only node);value=All}
        | "usersort"->{sort=sort_ref node;value=All}
        | "add"->
          let sort=match expected with Some sort->sort | None->unsupported "untyped color alternatives" in
          {sort;value=Alternatives(List.map(expression ~expected:sort)(X.elements node))}
        | "tuple"->
          let args=X.elements node in
          (match expected,args with
           | Some ({domain=Product fields;_} as sort),_->
             (match args with
              | [arg] when X.tag (unwrap arg)="variable"->
                let value=expression arg in
                if same sort value.sort then value
                else if Array.length fields=1 then {sort;value=Tuple [|expression ~expected:fields.(0) arg|]}
                else unsupported "tuple arity mismatch"
              | _->
                if List.length args<>Array.length fields then unsupported "tuple arity mismatch";
                {sort;value=Tuple (Array.of_list(List.mapi(fun i arg->expression ~expected:fields.(i) arg)args))})
           | _,[arg]->expression ?expected arg
           | None,(_::_::_)->
             let terms=Array.of_list(List.map (fun arg->expression arg) args) in
             let fields=Array.map(fun (term:expression)->term.sort)terms in
             let size=product(Array.map(fun sort->sort.size)fields) in
             {sort={name="tuple";size;domain=Product fields};value=Tuple terms}
           | _->unsupported "tuple without a product domain")
        | kind->unsupported ("unsupported colored term "^kind) in
      Option.iter(fun s->require_same s expr.sort)expected;
      expr in
    let rec multiset expected node =
      let node=unwrap node in
      match X.tag node,X.elements node with
      | "numberof",[weight;value]->
        let weight=unwrap weight in
        if X.tag weight<>"numberconstant" then unsupported "invalid token multiplicity";
        let n=integer "value" weight in
        if Z.sign n<0 then unsupported "negative token multiplicity";
        Number(n,expression ~expected value)
      | "numberof",[value]->Number(Z.one,expression ~expected value)
      | "add",terms->Add(List.map(multiset expected)terms)
      | "subtract",first::rest->Subtract(multiset expected first,List.map(multiset expected)rest)
      | ("variable" | "useroperator" | "dotconstant" | "finiteintrangeconstant"
        | "tuple" | "all" | "usersort" | "successor" | "predecessor"),_->
        Number(Z.one,expression ~expected node)
      | tag,_->unsupported ("unsupported multiset inscription "^tag) in
    let rec compare op a b =
      match op,a.value,b.value with
      | (Eq | Ne),Tuple left,Tuple right->
        let fields=Array.map2(compare op)left right |> Array.to_list in
        if op=Eq then And fields else Or fields
      | _->Compare(op,a,b) in
    let rec guard node =
      let node=unwrap node in
      let kind=X.tag node and terms=X.elements node in
      match kind,terms with
      | "and",_->And(List.map guard terms)
      | "or",_->Or(List.map guard terms)
      | _,[a;b]->
        let comparison=match kind with
          | "equality"->Eq | "inequality"->Ne
          | "lessthan"->Lt | "lessthanorequal"->Le
          | "greaterthan"->Gt | "greaterthanorequal"->Ge
          | _->unsupported ("unsupported guard "^kind) in
        let against (other:expression) node =
          match other.sort.domain with
          | Product _->expression ~expected:other.sort node
          | _->expression node in
        let a,b=match X.tag (unwrap a),X.tag (unwrap b) with
          | "tuple",tag when tag<>"tuple"->let b=expression b in against b a,b
          | tag,"tuple" when tag<>"tuple"->let a=expression a in a,against a b
          | _->expression a,expression b in
        if not(singleton a && singleton b) then unsupported "guard operand denotes multiple colors";
        (match a.sort.domain,b.sort.domain with
         | Range _,Range _->()
         | _->require_same a.sort b.sort);
        compare comparison a b
      | _->unsupported ("unsupported guard "^kind) in
    let rec pages parent =
      List.concat_map(fun p->
          validate_children ["page";"place";"transition";"arc";"name";"graphics";"toolspecific"] p;
          p::pages p)(named "page" parent) in
    let pages=pages net in
    if pages=[] then unsupported "missing PNML page";
    let nodes name=List.concat_map(named name)pages in
    let place_ids=Hashtbl.create 16 and event_ids=Hashtbl.create 16 in
    let places=Array.of_list(List.mapi(fun i node->
        check();
        validate_children ["name";"type";"hlinitialMarking";"graphics";"toolspecific"] node;
        let id=id node in
        insert place_ids id i;
        let sort=X.one "type" node |> X.one "structure" |> only |> sort_ref in
        let initial=match X.optional "hlinitialMarking" node with
          | None->Int_map.empty
          | Some marking->evaluate ~check [||] (multiset sort (X.one "structure" marking)) in
        {id;sort;initial})(nodes "place")) in
    let event_nodes=nodes "transition" in
    List.iteri(fun i node->
        validate_children ["name";"condition";"graphics";"toolspecific"] node;
        if Hashtbl.mem place_ids (id node) then unsupported "ambiguous place and transition identifier";
        insert event_ids (id node) i)event_nodes;
    let arcs=Array.make (List.length event_nodes) ([],[]) in
    List.iter(fun node->
        check();
        validate_children ["name";"hlinscription";"graphics";"toolspecific"] node;
        let source=X.attr "source" node and target=X.attr "target" node in
        let place,event,input=match Hashtbl.find_opt place_ids source with
          | Some p->p,lookup event_ids target,true
          | None->lookup place_ids target,lookup event_ids source,false in
        let inscription=X.one "hlinscription" node |> X.one "structure" |> multiset places.(place).sort in
        let arc={place;inscription} in
        let pre,post=arcs.(event) in
        arcs.(event)<-(if input then arc::pre,post else pre,arc::post))(nodes "arc");
    let events=Array.of_list(List.mapi(fun i node->
        check();
        let inputs,outputs=arcs.(i) in
        let guard=match X.optional "condition" node with
          | None->True
          | Some c->guard (X.one "structure" c) in
        let rec expressions acc expression =
          match expression.value with
          | Variable v->Int_set.add v acc
          | Shift(v,_)->expressions acc v
          | Tuple terms->Array.fold_left expressions acc terms
          | Alternatives terms->List.fold_left expressions acc terms
          | Constant _ | All | Subset _->acc in
        let rec multisets acc = function
          | Number(_,expr)->expressions acc expr
          | Add terms->List.fold_left multisets acc terms
          | Subtract(first,rest)->List.fold_left multisets (multisets acc first) rest in
        let rec guards acc = function
          | True->acc
          | Compare(_,left,right)->expressions (expressions acc left) right
          | And terms | Or terms->List.fold_left guards acc terms in
        let bound=List.fold_left(fun acc a->multisets acc a.inscription)
            (guards Int_set.empty guard)(inputs @ outputs) in
        {id=id node;inputs=List.rev inputs;outputs=List.rev outputs;guard;variables=Int_set.elements bound})
        event_nodes) in
    {places;events;variables}
end

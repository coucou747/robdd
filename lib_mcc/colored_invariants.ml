open Apron

let aggregate (plan:Colored_slots.plan) =
  let places=Array.mapi(fun i (p:Colored_slots.place)->
      Petri_reduction.Net.{id=p.id;initial=Colored_slots.token_total plan Colored_slots.initial i})plan.places in
  let arcs=List.map(fun (a:Colored_slots.arc)->a.place,Z.of_int a.weight) in
  (* Every binding has the same effect on total tokens per place. Erasing
     colors and guards therefore preserves these conservation equations. *)
  let transitions=Array.map(fun (e:Colored_slots.event)->
      Petri_reduction.Net.transition e.id (arcs e.inputs) (arcs e.outputs))plan.events in
  Petri_reduction.Net.{places;transitions}

let coefficient z = Coeff.Scalar (Scalar.Mpqf (Mpqf.of_string (Z.to_string z)))
let constraint_ kind offset terms =
  let terms=List.map(fun (place,weight)->coefficient weight,place)terms in
  Lincons0.make (Linexpr0.of_list None terms (Some(coefficient offset))) kind

let prove ~check (plan:Colored_slots.plan) queries =
  let dimension=Array.length plan.places in
  (* An optional proof must leave the explicit traversal available on large
     incidence matrices or when the polyhedron grows beyond its limit. *)
  if dimension=0 || dimension>256 || Array.length plan.events>100_000/dimension then []
  else
    let net=aggregate plan in
    let incidence=Petri_reduction.Incidence.make net in
    let invariants=Petri_reduction.Invariants.basis ~check incidence in
    let rows=Array.to_list(Array.map(fun weights->
        let total=Array.fold_left Z.add Z.zero
            (Array.mapi(fun i (p:Petri_reduction.Net.place)->Z.mul weights.(i) p.initial)net.places) in
        constraint_ Lincons0.EQ (Z.neg total) (Petri_reduction.Net.dense_arcs weights))
        invariants) in
    let domain=List.init dimension(fun p->constraint_ Lincons0.SUPEQ Z.zero [p,Z.one]) in
    let capacities=Array.to_list(Array.mapi(fun p field->p,field)plan.coordinates)
      |> List.filter_map(fun (p,field)->
          if field<0 then None else
            Some(constraint_ Lincons0.SUPEQ (Z.of_int plan.sizes.(plan.anchor)) [p,Z.minus_one])) in
    let manager=Polka.manager_alloc_loose() in
    let limit operation =
      let options=Manager.get_funopt manager operation in
      Manager.set_funopt manager operation {options with max_object_size=250_000} in
    let places=Colored_slots.index (Array.to_list(Array.map(fun (p:Colored_slots.place)->p.id)plan.places)) in
    let lookup=Hashtbl.find places in
    let steps_left=ref 8192 in
    let exception Proof_budget in
    try
      limit Manager.Funid_meet_lincons_array;
      let base=Abstract0.meet_lincons_array manager (Abstract0.top manager 0 dimension)
          (Array.of_list(rows @ domain @ capacities)) in
      (* The initial marking belongs to the relaxation. If its construction
         failed to retain it, the relaxation cannot certify any verdict. *)
      if Abstract0.is_bottom manager base then [] else
      List.filter_map(fun (id,goal,answer)->
          let query_steps=ref 1024 in
          let rec possible poly = function
            | []->true
            | (required,formula)::rest->
              check();
              if !query_steps=0 || !steps_left=0 then raise Proof_budget;
              decr query_steps;
              decr steps_left;
              let extend required fs=List.map(fun f->required,f)fs @ rest in
              match formula with
              | Property.True->required && possible poly rest
              | Property.False->not required && possible poly rest
              | Property.Neg f->possible poly ((not required,f)::rest)
              | Property.And fs when required->possible poly (extend true fs)
              | Property.Or fs when not required->possible poly (extend false fs)
              | Property.And fs | Property.Or fs->
                List.exists(fun f->possible poly ((required,f)::rest))fs
              | Property.Le(left,right)->
                (match Property.linear ~check lookup left right with
                 | None->possible poly rest
                 | Some (offset,terms)->
                   (* A negated comparison over integer token counts means
                      left - right >= 1, including in the rational relaxation. *)
                   let offset,terms=if required then
                       Z.neg offset,List.map(fun (p,w)->p,Z.neg w)terms
                     else Z.pred offset,terms in
                   let constraint_=constraint_ Lincons0.SUPEQ offset terms in
                   let restricted=Abstract0.meet_lincons_array manager poly [|constraint_|] in
                   not(Abstract0.is_bottom manager restricted) && possible restricted rest)
              | _->possible poly rest in
          try if possible base [true,goal] then None else Some(id,not answer)
          with Proof_budget | Manager.Error _->None)queries
    with Manager.Error _->[]

type upper_bound = { tokens : Z.t; transition : string option }

type t =
  | Always_enabled of string
  | Invariant_cover of {
      constant : Z.t;
      terms : (int * Z.t) list;
      bounds : (int * upper_bound) list;
      lower : Z.t option;
      upper : Z.t option;
    }

let prove ~check (net : Petri.t) (reduction : Reduction.t) =
  let numbers = Reduction.constants reduction in
  let upper = Array.mapi (fun place bound ->
      let known = match numbers.(place) with
        | Some value -> Some value
        | None when (Reduction.invariant_bounds reduction).(place) -> Some bound
        | None -> None in
      Option.map (fun tokens -> {tokens; transition=None}) known)
      (Reduction.bounds reduction) in
  let exception Unconditional of string in
  (* A guard with one variable prerequisite gives an upper bound on that
     place in every deadlock. Constant prerequisites can be discharged here. *)
  let rec add_guard id pending = function
    | [] ->
      (match pending with
       | None -> raise (Unconditional id)
       | Some (place, tokens) ->
         let tighter = match upper.(place) with
           | None -> true
           | Some current -> Z.lt tokens current.tokens in
         if tighter then upper.(place) <- Some {tokens; transition=Some id})
    | (place, weight) :: rest ->
      match numbers.(place), pending with
      | Some value, _ when Z.geq value weight -> add_guard id pending rest
      | None, None -> add_guard id (Some (place, Z.pred weight)) rest
      | _ -> () in
  let certify constant terms =
    check ();
    let add bound contribution =
      Option.bind bound (fun bound -> Option.map (Z.add bound) contribution) in
    let lower, highest = List.fold_left (fun (lowest, highest) (place, coefficient) ->
        let low = Z.mul coefficient (Option.value ~default:Z.zero numbers.(place)) in
        let high = Option.map (fun bound -> Z.mul coefficient bound.tokens) upper.(place) in
        if Z.sign coefficient > 0 then add lowest (Some low), add highest high
        else add lowest high, add highest (Some low))
        (Some constant, Some constant) terms in
    let excludes_zero = Option.fold ~none:false ~some:(fun n -> Z.sign n > 0) lower
                        || Option.fold ~none:false ~some:(fun n -> Z.sign n < 0) highest in
    if excludes_zero then
      let bounds = List.filter_map (fun (place, _) ->
          Option.map (fun limit -> place,limit) upper.(place)) terms in
      Some (Invariant_cover {constant; terms; bounds; lower; upper=highest})
    else None in
  let affine pivot equation =
    let constant, terms, denominator = Petri_reduction.Equations.numerator equation in
    let terms = match pivot with
      | None -> terms
      | Some place -> (place, Z.neg denominator) :: terms in
    certify constant terms in
  try
    Array.iter (fun (transition : Petri.transition) ->
        check ();
        add_guard transition.id None transition.pre) net.transitions;
    let conserved_group (group : Reduction.group) =
      if group.kind = Reduction.Exclusive && group.exact then
        let terms = Array.to_list (Array.map2 (fun i coefficient -> i,coefficient)
            group.places group.coefficients) in
        certify (Z.neg group.total) terms
      else None in
    match Array.find_map conserved_group (Reduction.groups reduction) with
    | Some _ as proof -> proof
    | None ->
      match List.find_map (fun (place, eq) -> affine (Some place) eq) (Reduction.equations reduction) with
      | Some _ as proof -> proof
      | None -> List.find_map (affine None) (Reduction.residual reduction)
  with Unconditional transition -> Some (Always_enabled transition)

let to_json net proof =
  let integer n = `String (Z.to_string n) in
  let optional_number = function None -> `Null | Some n -> integer n in
  let place i = `String net.Petri.places.(i).id in
  let details = match proof with
    | Always_enabled transition -> ["always_enabled", `String transition]
    | Invariant_cover {constant; terms; bounds; lower; upper} ->
      ["invariant", `Assoc [
        "constant", integer constant;
        "terms", `List (List.map (fun (i,c) ->
            `Assoc ["place", place i; "coefficient", integer c]) terms)];
       "upper_bounds", `List (List.map (fun (i,bound) ->
           `Assoc ["place", place i; "tokens", integer bound.tokens;
                   "transition", Option.fold ~none:`Null ~some:(fun id -> `String id) bound.transition]) bounds);
       "lower_in_deadlock", optional_number lower;
       "upper_in_deadlock", optional_number upper] in
  `Assoc (("kind", `String "certified_deadlock_cover") :: details)

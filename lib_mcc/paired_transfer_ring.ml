type t = { blocks : int; pairs : Z.t }
type block = { a : int; b : int; copy : int }

(* The local increase distinguishes the three roles by incidence alone. *)
let increasing (transition : Petri.transition) =
  match transition.pre, transition.post with
  | [(p,x);(q,y)], [(r,u);(s,v)] when Z.equal x Z.one && Z.equal y Z.one ->
    let pair =
      if Z.equal u (Z.of_int 2) && Z.equal v Z.one then Some (r,s)
      else if Z.equal v (Z.of_int 2) && Z.equal u Z.one then Some (s,r)
      else None in
    Option.bind pair (fun (a,copy) ->
        if a=p && copy<>q then Some {a; b=q; copy}
        else if a=q && copy<>p then Some {a; b=p; copy}
        else None)
  | _ -> None

let detect ~check (net : Petri.t) =
  let places=Array.length net.places in
  if places<6 || places mod 3<>0 || Array.length net.transitions<>places then None
  else
    let exception Mismatch in
    let require ok=if not ok then raise Mismatch in
    try
      let owner=Array.make places (-1) in
      let increases=Array.make places false in
      let blocks=Array.make (places / 3) {a=0; b=0; copy=0} in
      let added=ref 0 and pairs=ref Z.zero in
      let initial i=net.places.(i).initial in
      Array.iteri (fun i event ->
          check ();
          match increasing event with
          | None -> ()
          | Some block ->
            let a=initial block.a and b=initial block.b in
            let total=Z.add a b in
            (* Start with equal copies and reach balance using local increases. *)
            require (Z.sign a>0 && Z.equal a (initial block.copy)
                     && Z.leq a b && not (Z.testbit total 0));
            List.iter (fun place ->
                require (owner.(place)<0);
                owner.(place)<- !added) [block.a;block.b;block.copy];
            increases.(i)<-true;
            blocks.(!added)<-block;
            incr added;
            pairs:=Z.add !pairs (Z.shift_right total 1)) net.transitions;
      require (!added=Array.length blocks);
      let decreases=Array.make !added false and next=Array.make !added (-1) in
      let arcs entries=List.map (fun (p,n) -> p,Z.of_int n) entries |> Petri.Arcs.normalize in
      let transfer block=arcs [block.a,1;block.b,1;block.copy,1] in
      Array.iteri (fun i (event : Petri.transition) ->
          check ();
          if not increases.(i) then
            match event.pre, event.post with
            | ((p,_)::_ as pre), ((q,_)::_ as post) ->
              let source=owner.(p) in
              let block=blocks.(source) in
              if pre=arcs [block.a,3;block.copy,1] && post=arcs [block.a,2;block.b,1] then begin
                require (not decreases.(source));
                decreases.(source)<-true
              end else begin
                let target=owner.(q) in
                require (source<>target && next.(source)<0
                         && pre=transfer block && post=transfer blocks.(target));
                next.(source)<-target
              end
            | _ -> raise Mismatch) net.transitions;
      let visited=Array.make !added false and cursor=ref 0 in
      for _=1 to !added do
        check ();
        let i= !cursor in
        require (i>=0 && not visited.(i) && decreases.(i));
        visited.(i)<-true;
        cursor:=next.(i)
      done;
      require (!cursor=0);
      Some {blocks= !added; pairs= !pairs}
    with Mismatch -> None

let binomial ~check n k =
  let value=ref Z.one in
  for j=1 to k do
    check ();
    value:=Z.divexact (Z.mul !value (Z.sub n (Z.of_int (k-j)))) (Z.of_int j)
  done;
  !value

let count ~check {blocks=m; pairs=n} =
  let plus k=Z.add n (Z.of_int k) in
  let choose=binomial ~check in
  let columns=2*m-1 in
  let limit=if Z.lt n (Z.of_int m) then Z.to_int n else m in
  (* The unconstrained generating function is (1+z)^m / (1-z)^(2m).
     Step through its binomial coefficients without iterating over tokens. *)
  let all=ref Z.zero and left=ref Z.one and right=ref (choose (plus columns) columns) in
  for j=0 to limit do
    check ();
    all:=Z.add !all (Z.mul !left !right);
    if j<limit then begin
      left:=Z.divexact (Z.mul !left (Z.of_int (m-j))) (Z.of_int (j+1));
      right:=Z.divexact (Z.mul !right (plus (-j))) (plus (columns-j))
    end
  done;
  (* Exclude negative height N, then the two cases at height N-1,
     with one positive unit or one surplus pair, respectively. *)
  let excluded=Z.add (choose (plus (m-1)) (m-1))
      (Z.mul (Z.of_int m) (Z.add (choose (plus (m-3)) (m-2))
                                (choose (plus (m-2)) (m-1)))) in
  let states=Z.sub !all excluded in
  (* At a deadlock, all blocks use their minimum pair counts. Positive
     heights are unit-sized, and there must be at least two of them. *)
  let deadlocks=ref (if Z.equal n (Z.of_int m) then Z.one else Z.zero) in
  let last=min limit (m-1) in
  if last>=2 then begin
    let positions=ref (choose (Z.of_int m) 2) in
    let distributions=ref (choose (plus (m-5)) (m-3)) in
    for p=2 to last do
      check ();
      deadlocks:=Z.add !deadlocks (Z.mul !positions !distributions);
      if p<last then begin
        positions:=Z.divexact (Z.mul !positions (Z.of_int (m-p))) (Z.of_int (p+1));
        let remaining=m-p-1 in
        let top=plus (m-2*p-1) in
        distributions:=Z.divexact
            (Z.mul !distributions (Z.mul (Z.of_int remaining) (plus (-p))))
            (Z.mul top (Z.pred top))
      end
    done
  end;
  states,!deadlocks

let proof ring =
  `Assoc["kind",`String "paired_transfer_ring";"blocks",`Int ring.blocks;
         "pairs",`String (Z.to_string ring.pairs)]

let default_strategy = Robdds.Quotient.Uncanonicalized
module Make_with_encoding(Encoding:Encoding.S)(B:Robdds.Intf.S with type var=Case.t)=struct
  module Q=Robdds.Quotient.Make(B)
  module E=Encoding.Make(B)
  let create ~gravity ~width ~height ~variables ~domain =
    let started=Unix.gettimeofday () in
    let id x y=x,y and horizontal x y=width-1-x,y
    and vertical x y=x,height-1-y and half x y=width-1-x,height-1-y in
    let transforms=if gravity then [id;horizontal] else if width<>height then [id;horizontal;vertical;half]
      else [id;horizontal;vertical;half;(fun x y->height-1-y,x);(fun x y->y,width-1-x);
            (fun x y->y,x);(fun x y->width-1-y,height-1-x)] in
    let _,transforms=List.fold_left(fun (seen,acc) g->
      let key=List.init (width*height)(fun i->g (i mod width)(i/width)) in
      if List.mem key seen then seen,acc else key::seen,acc@[g]
    ) ([],[]) transforms in
    let observations transform=Array.of_list (List.concat (List.init height (fun y->
      List.concat (List.init width (fun x->let a,b=transform x y in
        let occupied=E.occupied width height 0 a b and white=E.piece width height 0 true a b in
        [occupied;white]))))) in
    let original=observations id in
    let c=Q.create ~variables ~domain ~observations:original
      ~images:(List.map observations transforms) ~prefer_true:(Array.make (Array.length original) false) in
    c.stats.relation_seconds <- c.stats.relation_seconds +. Unix.gettimeofday () -. started;
    List.length transforms,c
end

module Make = Make_with_encoding(Encoding.Classic)

module Var=struct
  type t=int
  let compare=Int.compare
  let equal=Int.equal
  let pp=Format.pp_print_int
  let index i=31-i
end
module type Factory=functor (V:Robdds.Intf.IndexedVariable) -> Robdds.Intf.S with type var=V.t
module Test(F:Factory)=struct
  module B=F(Var)
  module Fields=Chess.Binary_fields.Make(B)
  module S=Chess.Symbolic_space.Make(B)
  open B
  let source=[0;4] and target=[0;4;8] and next=[1;5;9]
  let assignment xs n v=
    List.mapi (fun bit var -> var,n land (1 lsl bit)<>0) xs
    |> List.assoc_opt v |> Option.value ~default:false
  let any=function [] -> f | xs -> disj xs
  let set variables mask size=List.init size Fun.id
    |> List.filter (fun n -> mask land (1 lsl n)<>0)
    |> List.map (Fields.value variables) |> any
  let run ()=
    (* Les champs sont entrelacés dans l'ordre ROBDD, sans être contigus. *)
    let eq=Fields.equal target next and lt=Fields.less target next in
    for a=0 to 7 do for b=0 to 7 do
      let get v=if List.mem v target then assignment target a v else assignment next b v in
      assert (fetch get eq=(a=b));
      assert (fetch get lt=(a<b));
      assert (Fields.decode get target=a);
      assert (fetch get (Fields.value target a));
      assert (fetch get (Fields.value target b)=(a=b))
    done done;
    assert (Fields.decode (Fields.bindings [0,true]) target=1);
    assert (Fields.decode (fun _ -> true) []=0);
    assert (equals (Fields.value [] 42) t);
    assert (equals (Fields.equal [] []) t);
    assert (equals (Fields.less [] []) f);
    let projection=S.create ~source ~target ~target_next:next in
    let edges=[0,0;0,3;0,5;1,2;3,7] in
    let partitions=List.map (fun (a,b) -> Fields.value source a &&& Fields.value next b) edges in
    let relation=disj partitions in
    for mask=0 to 255 do
      let states=set target mask 8 in
      let pre=S.before projection relation states in
      assert (equals pre (S.before_any projection partitions states));
      let total=ref 0 in
      for a=0 to 3 do
        let expected=List.exists (fun (x,y) -> x=a && mask land (1 lsl y)<>0) edges in
        if expected then incr total;
        assert (fetch (assignment source a) pre=expected)
      done;
      assert (count source pre= !total)
    done;
    for mask=0 to 15 do
      let states=set source mask 4 in
      List.iter (fun allowed ->
        let domain=set target allowed 8 in
        let image=S.after ~target:domain projection relation states in
        assert (equals image (S.after_any ~target:domain projection partitions states));
        let total=ref 0 in
        for b=0 to 7 do
          let expected=allowed land (1 lsl b)<>0 &&
            List.exists (fun (x,y) -> y=b && mask land (1 lsl x)<>0) edges in
          if expected then incr total;
          assert (fetch (assignment target b) image=expected)
        done;
        assert (count target image= !total)) [255;85]
    done;
    assert (equals (S.before_any projection [] t) f);
    assert (equals (S.after_any projection [] t) f);
    assert (equals (S.after projection relation t) (S.after_any projection partitions t));
    assert (equals (S.singleton source (assignment source 3)) (Fields.value source 3));
    assert (equals (S.singleton [] (fun _ -> false)) t);
    List.iter (fun (source,target,target_next) ->
      assert (try ignore (S.create ~source ~target ~target_next);false with Invalid_argument _ -> true))
      [[0;0],target,next; [1],target,next; source,[0],next]
end
module Plain=Test(Robdds.Plain.Make)
module Table=Test(Robdds.Table.Make)
module C68=Test(Robdds.C68.Make)
module C68MT=Test(Robdds.C68MT.Make(struct let workers=1 let segments=16 end))
let ()=Plain.run ();Table.run ();C68.run ();C68MT.run ()

open Lib_mcc
open Mcc_test_common

let case_1 () =
 let place i initial=({Petri.id="r"^string_of_int i;initial=Z.of_int initial}:Petri.place) in
 let transition id pre post=Petri.transition_of_arrays id (Array.map Z.of_int pre) (Array.map Z.of_int post) in
 let net places transitions={Petri.places;transitions;metadata=[]} in
 (* A conserved pair reconstructs the eliminated counter, including values >1. *)
 let pair=net [|place 0 3;place 1 0;place 2 5|] [|
   transition "move" [|1;0;5|] [|0;1;5|];transition "back" [|0;1;5|] [|1;0;5|]|] in
 compare pair (Z.of_int 15);
 let model=S.Compile.compile pair {Config.defaults with bound=Z.of_int 15;workers=1} in
 assert(List.length (S.Model.vars model)=2);
 let reduction=Option.get (S.Model.reduction model) in
 assert((Reduction.constants reduction).(2)=Some(Z.of_int 5));
 assert(Z.equal (Reduction.bounds reduction).(0)(Z.of_int 3));
 let graph=Explicit.explore ~bound:(Z.of_int 15) pair and reached=S.Explore.explore model in
 B.iter(fun bindings->
   let marking=S.Model.decode model(fun v->List.assoc v bindings) in
   assert(Array.exists((=)marking)graph.states);
   Array.iteri(fun i (p:Petri.place)->
     let formula=Property.Le(Property.Tokens[p.id],Property.Constant marking.(i)) in
     let satisfied=P.evaluate ~check:(fun()->()) model reached formula in
     assert(not(B.equals B.f (B.(&&&) (S.Model.marking model marking) satisfied)))
   )pair.places
 )(S.Model.vars model) reached;
 (* Four places with one token: exact conservation removes the empty code. *)
 let ring n=net (Array.init n(fun i->place i (if i=0 then 1 else 0)))
   (Array.init n(fun i->let pre=Array.make n 0 and post=Array.make n 0 in
    pre.(i)<-1;post.((i+1)mod n)<-1;transition(string_of_int i)pre post)) in
 let large=ring 130 in
 let model=S.Compile.compile large {Config.defaults with workers=1} in
 assert((S.Model.required_variables model)=8);
 assert(B.count_exact (S.Model.vars model)(S.Explore.explore model)="130");
 let unreduced=S.Compile.compile large {Config.defaults with reduction="none"} in
 assert(S.Model.required_variables unreduced>256);
 (* A single transition changes two independent conserved pairs. The automatic
    discovery must prove exclusivity without relying on NUPN metadata. *)
 let coupled=net [|place 0 1;place 1 0;place 2 1;place 3 0|] [|
  transition "go" [|1;0;1;0|] [|0;1;0;1|];transition "back" [|0;1;0;1|] [|1;0;1;0|]|] in
 compare coupled (Z.of_int 7);
 let r=Reduction.analyze coupled {Config.defaults with bound=Z.of_int 7} in
 assert(Z.equal (Reduction.after r)(Z.of_int 2));
 (* No conservation certificate for independent token producers. *)
 let sources=net(Array.init 257(fun i->place i 0))
   (Array.init 257(fun i->let post=Array.make 257 0 in post.(i)<-1;transition(string_of_int i)(Array.make 257 0)post)) in
 let r=Reduction.analyze sources Config.defaults in assert(Z.equal (Reduction.after r)(Z.of_int 514));
 let producers=S.Compile.compile sources Config.defaults in
 assert(S.Model.required_variables producers>256);
 assert(B.count_exact (S.Model.vars producers)(S.Model.initial producers)="1");
 let fixed=net [|place 0 2|] [|transition "disabled" [|3|] [|3|];transition "noop" [|0|] [|0|]|] in
 compare fixed (Z.of_int 3);
 let too_high=net [|place 0 2|] [||] in
 expect_status Bound_exceeded(fun()->S.Compile.compile too_high {Config.defaults with bounds="uniform"});
 let source_initial=net [|place 0 2|] [|transition "grow" [|0|] [|1|]|] in
 let growing=S.Compile.compile source_initial Config.defaults in
 assert((Reduction.bounds (Option.get (S.Model.reduction growing))).(0)=Z.of_int 2);
 expect_status Bound_exceeded(fun()->S.Explore.explore growing);
 expect_status Bound_exceeded(fun()->S.Compile.compile source_initial {Config.defaults with bounds="uniform"});
 let constant_auto=S.Compile.compile too_high Config.defaults in
 assert(B.count_exact (S.Model.vars constant_auto)(S.Explore.explore constant_auto)="1");
 assert(S.Model.decode constant_auto(fun _->false)=[|Z.of_int 2|]);
 print_endline "Structural reductions: reconstruction, bounds, exclusivity, constants and capacity passed"


let run () =
  case_1 ()

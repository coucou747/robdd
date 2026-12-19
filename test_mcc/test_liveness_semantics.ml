open Lib_mcc
open Colored_pnml
open Model
let () =
  let sort={name="color";size=2;domain=Enumeration true} in
  let x={sort;value=Variable 0} in
  let arc place={place;inscription=Number(Z.one,x)} in
  let event id from into={id;inputs=[arc from];outputs=[arc into];guard=True;variables=[0]} in
  let go=event "go" 0 1 and back=event "back" 1 0 in
  let red={sort;value=Constant 0} and blue={sort;value=Constant 1} in
  let base={places=[|{id="left";sort;initial=Int_map.singleton 0 Z.one};
                     {id="right";sort;initial=Int_map.empty}|];
    events=[|go;back|];variables=[|sort|]} in
  let red_cycle={base with events=[|go;{back with guard=Compare(Eq,x,red)}|]} in
  let blocked={base with events=[|go;{back with guard=Compare(Eq,x,blue)}|]} in
  let impossible={base with events=[|go;back;{go with id="impossible";guard=Compare(Ne,x,x)}|]} in
  let empty={base with places=Array.map(fun (p:place)->{p with initial=Int_map.empty})base.places} in
  let symmetric={base with places=[|{base.places.(0) with initial=Int_map.of_list[0,Z.one;1,Z.one]};base.places.(1)|]} in
  let symmetric_impossible={symmetric with events=impossible.events} in
  let no_events={base with events=[||]} in
  List.iter(fun (model,expected)->
    let graph=Option.get(Colored_optimization.exact_graph ~check:ignore
      ~deadline:(Unix.gettimeofday()+.5.) ~count:false model) in
    assert(graph.liveness=Some expected);
    let aggregate=Colored_input.aggregate ~check:ignore model (Simulation.initial model) in
    let non_live,_=Colored_parametric_symbolic.liveness ~check:ignore ~memory:(128*1024*1024)
      ~progress:(fun ~details:_ _->()) model aggregate in
    assert(Option.is_none non_live=expected);
    let path=Filename.temp_file "liveness-semantics" ".pnml" in
    Fun.protect ~finally:(fun()->Sys.remove path)(fun()->
      Out_channel.with_open_bin path(Unfold.write ~check:ignore ~max_bytes:1048576 model);
      let net=Pnml.parse path in
      let graph=Explicit.explore ~bound:(Z.of_int 2) net in
      let successors=Array.map(List.map(fun (_,target)->0,target))graph.edges in
      let evaluate=Explicit_ctl.make ~check:ignore successors
        ~atom:(fun state formula->Property.concrete_predicate net formula graph.states.(state)) in
      let obligations=Array.to_list(Array.mapi(fun i (_event:event)->
        let prefix="t"^string_of_int i^"_" in
        let ids=Array.to_list net.Petri.transitions |>List.filter_map(fun (tr:Petri.transition)->
          if String.starts_with ~prefix tr.id then Some tr.id else None) in
        Property.AG(Property.EF(Property.Fireable ids)))model.events) in
      assert((evaluate(Property.And obligations)).(0)=expected));
    if model==symmetric || model==symmetric_impossible then begin
      let result=Option.get(Colored_liveness.solve ~start:(Unix.gettimeofday())
        ~parsed:(Unix.gettimeofday()) ~check:ignore ~memory_bytes:(128*1024*1024)
        ~progress:(fun ?details:_ _ _->()) model) in
      let open Yojson.Safe.Util in
      assert(result |> member "verdicts" |> member "Liveness" = `Bool expected)
    end
  )[red_cycle,true;blocked,false;impossible,false;empty,false;
    symmetric,true;symmetric_impossible,false;no_events,true]

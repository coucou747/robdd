
module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  open Symbolic_arithmetic.Make(B)
  open Symbolic_image.Make(B)
  let token_value model i n =
    let bits=token_bits model i in
    if Z.sign n<0 || Z.numbits n>Array.length bits then f else
    all(Array.to_list(Array.mapi(fun b bit->if Z.testbit n b then bit else not' bit)bits))
  let marking model marking=
    domain model &&& all(Array.to_list(Array.mapi(token_value model)marking))
  let with_initial model initial = { model with initial=initial &&& domain model }
  let witness ?(check=(fun()->())) ?(allow_incomplete=false) model ~reached ~target =
    let exception Missing_path in
    if equals target f then None else try
      let pick set =
        let exception Found of Z.t array in
        try iter(fun bindings->raise(Found(decode model(fun v->List.assoc v bindings)))) model.vars set;
          Status.fail Internal_error "empty witness layer"
        with Found marking->marking in
      let layers=ref[target] and frontier=ref target and seen=ref target in
      while equals f (!frontier &&& model.initial) do
        check();let next=pre ~check model !frontier &&& reached &&& not' !seen in
        if equals next f then begin
          if allow_incomplete then raise Missing_path;
          Status.fail Internal_error "target has no reachable witness"
        end;
        seen:= !seen ||| next;frontier:=next;layers:=next::!layers
      done;
      let first=pick (!frontier &&& model.initial) in
      let current=ref first and trace=ref [] and markings=ref[first] in
      List.iter(fun layer->
        check();let source=marking model !current in
        let event=Array.find_opt(fun event->not(equals f (image model event source &&& layer)))model.events in
        let event=match event with Some e->e | None->Status.fail Internal_error "broken witness layer" in
        let next=pick(image model event source &&& layer) in
        let exact=Petri.fire (Petri.transition model.net event.id) !current in
        if exact<>next then Status.fail Internal_error "witness firing mismatch";
        current:=next;trace:=event.id::!trace;markings:=next::!markings
      )(List.tl !layers);
      Some(List.rev !trace,List.rev !markings)
    with Missing_path->None

  let bits_le bits limit=bits_le bits limit
  let add_bits width left right carry=add_bits width left right carry
  let multiply_bits width bits coefficient=multiply_bits width bits coefficient
end

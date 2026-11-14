let implementation = ref "c68"
let workers = ref 4
let segments = ref 256
module Q=Robdds.Quotient
let model=ref "rook" and strategy=ref "filter" and horizon=ref (-1)
let ()=Arg.parse ["--workers", Arg.Set_int workers, "Travailleurs c68MT (défaut : 4)";
    "--segments", Arg.Set_int segments, "Segments c68MT (défaut : 256)";
    "--implementation",Arg.Symbol(["c68";"c68mt"],(:=) implementation),"Backend (défaut : c68)";"--model",Arg.Symbol(["rook";"kbn"],(:=) model),"Finale spécialisée";
                  "--canonicalization",Arg.Symbol(Q.strategies,(:=) strategy),"Stratégie";
                  "--max-plies",Arg.Set_int horizon,"Horizon KBNK"] (fun _->raise(Arg.Bad "argument")) "qualification spécialisée"
module O=struct let strategy=Q.of_string !strategy let copies=Q.copies strategy end
let ()=if !model="rook" then begin
  let module K=Chess.King_rook_symbolic in
  let module V=K.Var_with_copies(O) in
  let module B=(val (if !implementation="c68mt" then (module Robdds.C68MT.Make(struct let workers = !workers let segments = !segments end)(V) : Robdds.Intf.S with type var = V.t) else (module Robdds.C68.Make(V) : Robdds.Intf.S with type var = V.t))) in
  let module S=K.Make_with_options(B)(O) in
  Printf.eprintf "Roi-tour %s : construction…\n%!" !strategy;
  let r=S.build () in
  let c=S.counts r in
  assert(c.white.winning=175168 && c.white.drawn=3612 && c.black.winning=201700 && c.black.drawn=25856);
  let p=Chess.King_rook.{white_king=50;black_king=56;rook=Some 1;turn=White} in
  assert(S.outcome r p=Chess.King_rook.Mate_in 1 && S.best_moves r p<>[]);
  Printf.printf "{\"qualified\":true,\"white_win\":%d,\"black_win\":%d}\n%!" c.white.winning c.black.winning
end else begin
  let module K=Chess.King_bishop_knight in
  let module V=K.Var_with_copies(O) in
  let module B=(val (if !implementation="c68mt" then (module Robdds.C68MT.Make(struct let workers = !workers let segments = !segments end)(V) : Robdds.Intf.S with type var = V.t) else (module Robdds.C68.Make(V) : Robdds.Intf.S with type var = V.t))) in
  let module S=K.Make_with_options(B)(O) in
  Printf.eprintf "KBNK %s : construction…\n%!" !strategy;
  let max_plies=if !horizon<0 then None else Some !horizon in
  let r=S.build ?max_plies ~on_layer:(fun l->Printf.eprintf "couche %d : %d\n%!" l.S.plies l.positions) () in
  let expected=[|1840;1200;3216;15960;39752;45192;48396;40408;42720;
  56240;95208;142084;189592;190296;139684;118004;114200;119780;127480;
  216552;350136;484868;576832;584456;729040;949808;1278384;1531500;
  1434268;859400;261004;33580;1104|] in
  Array.iteri(fun i expected->if !horizon<0 || 2*i+1<= !horizon then
    assert(B.count (List.init 26(fun i->i,0)) (Option.get(S.exact_mates r K.White (2*i+1)))=expected)) expected;
  if max_plies=None then begin
    assert(S.complete r);
    assert(S.totals ~present_only:true r=(10822184,Some 53320,11188168,Some 2472416))
  end;
  Printf.printf "{\"qualified\":true,\"complete\":%b}\n%!" (S.complete r)
end

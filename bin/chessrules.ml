module R=Chess.Endgame_rules
module E=Chess.Endgames
module M=Chess.Material_endgames
let piece=function E.King->"K"|E.Queen->"Q"|E.Rook->"R"|E.Bishop->"B"|E.Knight->"N"|E.Pawn->"P"
let material m=String.concat ""(List.filter_map(fun(c,p)->if c=E.White then Some(piece p)else None)m)^"v"^
 String.concat ""(List.filter_map(fun(c,p)->if c=E.Black then Some(piece p)else None)m)
let ()=
 let selected=ref [] and output=ref "chessrules.md" and implementation=ref "c68mt" in
 let workers=ref 4 and segments=ref 256 and canonicalization=ref "none" and list=ref false in
 let options=["--rule",Arg.String(fun id->selected:=id:: !selected),"ID (répétable)";
 "--output",Arg.Set_string output,"Rapport Markdown";"--list-rules",Arg.Set list,"Lister le catalogue";
 "--implementation",Arg.Symbol(["c68";"c68mt"],(:=)implementation),"Backend (défaut : c68mt)";
 "--workers",Arg.Set_int workers,"Travailleurs c68mt";"--segments",Arg.Set_int segments,"Segments c68mt";
 "--canonicalization",Arg.Symbol("auto"::Robdds.Quotient.strategies,(:=)canonicalization),"Canonisation (défaut : none)"] in
 Arg.parse options (fun s->raise(Arg.Bad("Argument inconnu : "^s))) "Vérificateur du catalogue des finales";
 if !list then (List.iter(fun r->Printf.printf "%s\t%s\n" r.R.id r.predicate) R.registry;exit 0);
 let started=Unix.gettimeofday() and results=ref [] and timings=ref [] and technical=ref None and active=ref None in
 let rules=if !selected=[] then R.registry else List.map(fun id->match List.find_opt(fun r->r.R.id=id)R.registry with
  |Some r->r |None->prerr_endline("Règle inconnue : "^id);exit 2)(List.sort_uniq compare !selected) in
 let roots=List.concat_map(fun r->r.R.roots)rules in
 let mirror m=M.normalize(List.map(fun(c,p)->R.other c,p)m) in
 let materials=M.closure(roots @ List.map mirror roots) in
 let needs_dtm=M.closure(List.concat_map(fun (r:R.rule)->if r.R.dtm then r.roots @ List.map mirror r.roots else [])rules) in
 timings:=List.map(fun material->{R.material;wdl=0.;dtm=0.})materials;
 let report ()=
  let tmp= !output ^ ".tmp" in
  let oc=open_out tmp in
  let p fmt=Printf.fprintf oc fmt in
  try
   p "# Vérification des règles de finales\n\n";
   p "Paramètres : `%s`, workers=%d, segments=%d, canonisation=%s. Temps total : %.3f s.\n\n" !implementation !workers !segments !canonicalization (Unix.gettimeofday()-.started);
   p "Certification relative aux tables exhaustives calculées, sans règle des 50 coups. Ensembles physiques développés ; gain du camp nommé, indépendant du trait. Mat à zéro ; DTM en demi-coups ; coups du gagnant = (d+1)/2. Les compteurs FEN 0 1 sont conventionnels.\n\n";
   p "Définitions : pion sûr = roi défenseur non adjacent au pion, ou pion protégé par son roi. Les cases clés sont limitées à l’échiquier. La course garde le roi attaquant immobile, exige toute la colonne devant le pion libre de ce roi, autorise les poussées simples et le double pas initial, et quantifie toutes les réponses légales du roi défenseur jusqu’à une promotion dame ou tour non capturable et sans pat. Le carré de KPK-09 est géométrique, sans aide du roi attaquant.\n\n";
   p "| Matériel | W/D/L (s) | DTM (s) | Cumul (s) |\n|---|---:|---:|---:|\n";
   let cumulative=ref 0. in
   List.iter(fun t->cumulative:= !cumulative+.t.R.wdl+.t.dtm;
    let wdl=if t.wdl=0. then "en attente" else Printf.sprintf "%.3f" t.wdl in
    let dtm=if not(List.mem t.material needs_dtm)then "—" else if t.dtm=0. then "en attente" else Printf.sprintf "%.3f" t.dtm in
    p "| %s | %s | %s | %.3f |\n"(material t.material)wdl dtm !cumulative)(!timings);
   p "\n| Règle | Couleur | Trait | Domaine | Statut | Vérification (s) | Détail |\n|---|---|---|---:|---|---:|---|\n";
   List.iteri(fun i r->p "| %s | %s | %s | %d | %s | %.3f | [détail](#resultat-%d) |\n"
    r.R.rule.id (R.color_name r.color)(R.color_name r.turn)r.domain (R.status_name r.status)r.seconds i)(List.rev !results);
   List.iter(fun rule->List.iter(fun color->List.iter(fun turn->
    if not(List.exists(fun r->r.R.rule.id=rule.R.id && r.color=color && r.turn=turn)!results)then
     p "| %s | %s | %s | — | en attente | — | — |\n" rule.id (R.color_name color)(R.color_name turn)
   )(R.turns rule color))R.colors)rules;
   List.iteri(fun i r->
    p "\n<a id=\"resultat-%d\"></a>\n\n## %s — %s, trait %s\n\n" i r.R.rule.id (R.color_name r.color)(R.color_name r.turn);
    p "Prédicat testé : Legal ∧ %s.\n\n"r.rule.predicate;
    p "Conclusion attendue : %s. Résultat réel : **%s** ; domaine : %d ; %.3f s.\n\n%s\n"
     (R.conclusion r.rule r.color r.turn)
     (R.status_name r.status)r.domain r.seconds r.detail;
    Option.iter(fun w->p "\n%s\n\n```chess\n%s\n```\n"
     (if w.R.example then "Exemple (distinct d’un contre-exemple)." else "Témoin de violation.")w.source;
     Option.iter(fun move->p "\nCoup : `%s`.\n" move)w.move;
     Option.iter(fun fen->p "\nDestination du même coup :\n\n```chess\n%s\n```\n"fen)w.destination)r.witness)(List.rev !results);
   Option.iter(fun message->p "\nErreur technique : %s\n" message)!technical;
   close_out oc;Sys.rename tmp !output
  with exn->close_out_noerr oc;raise exn in
 try
  if !workers<=0 || !segments<=0 then invalid_arg "workers et segments doivent être positifs";
  report();
  let module C=struct let max_pieces=List.fold_left(fun n m->max n(List.length m))2 materials
   let squares=List.init 64(fun s->s mod 8,s/8) end in
  let module O=struct
   let strategy=if !canonicalization="auto" then Chess.Symetries.default_strategy else Robdds.Quotient.of_string !canonicalization
   let copies=Robdds.Quotient.copies strategy
   let order=M.Interleaved end in
  let module V=M.Variables_with_copies(C)(O) in
  let module B=(val(if !implementation="c68mt" then
   (module Robdds.C68MT.Make(struct let workers= !workers let segments= !segments end)(V):Robdds.Intf.S with type var=V.t)
   else (module Robdds.C68.Make(V):Robdds.Intf.S with type var=V.t))) in
  let module Check=R.Make(B)(C)(O) in
  List.iter(fun timing->
   Printf.eprintf "Construction WDL %s\n%!"(material timing.R.material);
   let time=Unix.gettimeofday() in ignore(Check.G.solve timing.material);
   timing.wdl<-Unix.gettimeofday()-.time;report())!timings;
  List.iter(fun timing->if List.mem timing.R.material needs_dtm then begin
   Printf.eprintf "Distances %s\n%!"(material timing.material);
   let time=Unix.gettimeofday() in ignore(Check.G.solve ~distances:true timing.material);
   timing.dtm<-Unix.gettimeofday()-.time;report()
  end)!timings;
  List.iter(fun rule->List.iter(fun color->List.iter(fun turn->
   Printf.eprintf "Vérification %s (%s, trait %s)\n%!"rule.R.id(R.color_name color)(R.color_name turn);
   active:=Some(rule,color,turn);
   let transversal=List.mem rule.id ["WDL-01";"WDL-02";"DTM-01";"DTM-02"] in
   let relevant=if transversal then rule.roots else [List.nth rule.roots (if color=E.White then 0 else 1)] in
   let checks=List.map(fun m->Check.run rule (Check.lookup m)color turn)relevant in
   let total=List.fold_left(fun n r->n+r.R.domain)0 checks in
   let bad=List.find_opt(fun r->r.R.status=R.Counterexample)checks in
   let base=match bad with Some r->r|None->List.hd checks in
   let result={base with R.domain=total;status=(if total=0 then R.Empty else if bad<>None then R.Counterexample else R.Valid);
    seconds=List.fold_left(fun s r->s+.r.R.seconds)0. checks;
    detail=(if transversal then "Domaine : union disjointe des matériels de la fermeture du catalogue. " ^
      String.concat "; "(List.map(fun (r:R.result)->Printf.sprintf "%s : %d" (material r.R.material)r.domain)checks) ^
      ". " ^ base.detail else base.detail)} in
   results:=result:: !results;active:=None;report()
  )(R.turns rule color))R.colors)rules;
  let ok=List.for_all(fun r->if r.R.rule.expected_refutation then r.status=R.Counterexample else r.status=R.Valid)!results in
  exit(if ok then 0 else 1)
 with exn->technical:=Some(Printexc.to_string exn);
  Option.iter(fun(rule,color,turn)->results:={R.rule;color;turn;material=List.hd rule.roots;domain=0;
   status=R.Error;seconds=0.;detail=Printexc.to_string exn;witness=None}:: !results)!active;
  (try report()with _->());prerr_endline(Printexc.to_string exn);exit 2

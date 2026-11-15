(** Catalogue executable. Geometry never consults WDL to define hypotheses. *)
open Endgames
module M=Material_endgames
let other=function White->Black | Black->White
let colors=[White;Black]
let color_name=function White->"Blancs" | Black->"Noirs"
let sq s=s mod 8,s/8
let distance a b=max (abs(a mod 8-b mod 8)) (abs(a/8-b/8))
let parity s=(s mod 8+s/8) mod 2

(** Bounded pursuit with a stationary attacking king, in white orientation. *)
let pursuit ak =
 let memo=Hashtbl.create 1024 in
   let pawn_attacks p k=k/8=p/8+1 && abs(k mod 8-p mod 8)=1 in
   let promotion_safe p dk =
     (distance p dk>1 || distance p ak<=1) &&
     List.exists(fun queen->
       let attacked k =
         let dx=abs(k mod 8-p mod 8) and dy=abs(k/8-p/8) in
         let aligned=dx=0 || dy=0 || (queen && dx=dy) in
         let blocks=distance p ak+distance ak k=distance p k &&
           (ak mod 8-p mod 8)*(k/8-p/8)=(ak/8-p/8)*(k mod 8-p mod 8) in
         aligned && not blocks in
       attacked dk || List.exists(fun k->k<>p && k<>ak && distance k ak>1 && not(attacked k))
        (List.filter(fun k->distance dk k=1)(List.init 64 Fun.id))) [true;false] in
   let rec wins p dk attacker =
    match Hashtbl.find_opt memo (p,dk,attacker) with Some v->v | None->
    let value=if attacker then
      let pushes=if p/8=1 then [p+8;p+16] else [p+8] in
      List.exists(fun dest->dest<64 && dest<>ak && dest<>dk &&
        (dest-p<>16 || (p+8<>ak && p+8<>dk)) &&
        (if dest/8=7 then promotion_safe dest dk else wins dest dk false)) pushes
    else
      let replies=List.filter(fun k->distance k dk=1 && k<>ak && distance k ak>1 && not(pawn_attacks p k)) (List.init 64 Fun.id) in
      replies<>[] && List.for_all(fun k->k<>p && wins p k true) replies in
    Hashtbl.add memo (p,dk,attacker) value;value
 in wins

let material color pieces=M.normalize ((White,King)::(Black,King)::pieces color)
type rule={id:string; predicate:string; expected_refutation:bool; dtm:bool; roots:M.material list}
let pawn c=material c (fun c->[c,Pawn])
let bounds=["KQK-01",[Queen],[],10;"KRK-01",[Rook],[],16;
  "KBBK-01",[Bishop;Bishop],[],19;"KBNK-01",[Bishop;Knight],[],33;
  "KRRK-01",[Rook;Rook],[],7;"KQKR-01",[Queen],[Rook],35;
  "KQKB-01",[Queen],[Bishop],17;"KQKN-01",[Queen],[Knight],21;
  "KRKN-01",[Rook],[Knight],40;"KRKB-01",[Rook],[Bishop],29]
let bound_material c a b=material c (fun c->List.map (fun p->c,p) a @ List.map(fun p->other c,p) b)
let catalogue_roots=List.concat_map(fun c->pawn c::material c (fun c->[c,Bishop;c,Pawn])::
  material c (fun c->[c,Knight])::material c (fun c->[c,Bishop])::
  List.map(fun (_,a,b,_)->bound_material c a b) bounds) colors
let descriptions=[
 "KPK-01","Course bornée, trait attaquant, roi attaquant immobile, corridor libre ; aucune interception sur le trajet ; promotion Q/R non capturable et sans pat";
 "KPK-02","Course bornée, départ au trait défenseur, roi attaquant immobile, corridor libre ; aucune interception sur le trajet (double pas initial autorisé) ; promotion Q/R non capturable et sans pat";
 "KPK-03","Pion b–g rangées 2–4 ; roi colonne du pion ou colonne adjacente, deux rangées devant ; pion sûr ; hors pat";
 "KPK-04","Pion b–g rangées 5–7 ; roi colonne du pion ou colonne adjacente, une ou deux rangées devant ; pion sûr ; hors pat";
 "KPK-05","Pion c–f rangée 5 ; roi immédiatement devant en sixième ; pion sûr";
 "KPK-06","P=f4, K=f5, k=f7, f dans c–f ; gain au trait défenseur, nulle au trait attaquant";
 "KPK-07","Pion a/h ; défenseur au coin de promotion";
 "KPK-08","Pion a/h rangées 5–7 ; roi b7/b8 ou g7/g8 ; pion sûr ; hors pat";
 "KPK-09","Contrôle négatif : distance Chebyshev au coin de promotion ≤ nombre de poussées (double pas initial inclus) + tempo défenseur implique nulle";
 "KPK-10","Contrôle négatif : opposition directe (une case entre les rois) implique gain attaquant";
 "KPK-M01","Depuis la course au trait attaquant : il existe une poussée légale préservant gain et course, ou une promotion gagnante";
 "KPK-M02","Tous les coups légaux du roi atteignant une case clé sûre, hors pat, gagnent";
 "KPK-M03","Famille KPK-06 au trait défenseur : toute réponse laisse une continuation gagnante";
 "KPK-M04","Nulle non terminale KPK-07 au trait défenseur : il existe un coup conservant la nulle";
 "KPK-M05","Coups préservant le gain : partition en DTM optimal (d−1) et sous-optimal (>d−1)";
 "MIN-01","Roi et fou contre roi : toutes les positions légales sont nulles";
 "MIN-02","Roi et cavalier contre roi : toutes les positions légales sont nulles";
 "MIN-03","Deux fous du même camp sur la même couleur de cases contre roi : nulle";
 "BKP-01","Mauvais fou et pion a/h ; roi défenseur au coin de promotion : nulle";
 "WDL-01","Gagnant au trait, hors terminaux : existence d’un successeur gagnant pour le même camp";
 "WDL-02","Nulle non terminale : existence d’un successeur nul";
 "DTM-01","Gagnant au trait : existence d’un coup de distance d−1 ; aucun coup gagnant plus court";
 "DTM-02","Perdant au trait hors mat : tous les successeurs ont distance ≤d−1 ; au moins un atteint d−1"]
let registry=List.map(fun (id,predicate)->
 let roots=if List.mem id ["WDL-01";"WDL-02";"DTM-01";"DTM-02"] then M.closure catalogue_roots
 else List.map(fun c->match id with
 | "MIN-01"->material c (fun c->[c,Bishop])
 | "MIN-02"->material c (fun c->[c,Knight])
 | "MIN-03"->material c (fun c->[c,Bishop;c,Bishop])
 | "BKP-01"->material c (fun c->[c,Bishop;c,Pawn])
 | _->pawn c) colors in
 {id;predicate;roots;dtm=List.mem id ["KPK-M05";"DTM-01";"DTM-02"];
 expected_refutation=List.mem id ["KPK-09";"KPK-10"]}) descriptions @
 List.map(fun(id,a,b,n)->{id;predicate=Printf.sprintf "Positions gagnantes du camp nommé ; maximum (d+1)/2 = %d coups ; borne supérieure et atteinte (fous opposés pour KBBK)" n;
 roots=List.map(fun c->bound_material c a b) colors;dtm=true;expected_refutation=false}) bounds

type status=Valid | Counterexample | Empty | Pending | Error
let conclusion rule color turn =
 let draw=List.mem rule.id ["MIN-01";"MIN-02";"MIN-03";"BKP-01";"KPK-07";"KPK-09"] || (rule.id="KPK-06" && turn=color) in
 let claim=if draw then "nulle" else if List.mem_assoc rule.id (List.map(fun (id,_,_,n)->id,n) bounds) then rule.predicate
 else if String.contains rule.id 'M' || List.mem rule.id ["WDL-01";"WDL-02";"DTM-01";"DTM-02"] then rule.predicate
 else "gain des " ^ color_name color in
 claim ^ (if rule.expected_refutation then " (réfutation attendue)" else "")
let status_name=function Valid->"valide" | Counterexample->"contre-exemple" | Empty->"domaine vide" | Pending->"en attente" | Error->"erreur"
type witness={source:string; move:string option; destination:string option; example:bool}
type result={rule:rule; color:color; turn:color; material:M.material; domain:int; status:status;
 seconds:float; detail:string; witness:witness option}
type timing={material:M.material;mutable wdl:float;mutable dtm:float}

 let turns rule color=match rule.id with
  | "KPK-01"|"KPK-M01"|"KPK-M02"|"KPK-M05"|"WDL-01"|"DTM-01"->[color]
  | "KPK-02"|"KPK-M03"|"KPK-M04"|"DTM-02"->[other color]
  | _->colors

module Make(B:Robdds.Intf.S with type var=int*int)(C:M.Config)
 (O:sig val strategy:Robdds.Quotient.strategy val copies:int end)=struct
 module G=M.Make_with_options(B)(C)(O)
 open B
 let union xs=List.fold_left (|||) f xs
 let inter xs=List.fold_left (&&&) t xs
 let empty x=equals x f
 let lookup m=match G.lookup m with Some t->t | None->failwith "Table manquante"
 let winner table color turn=let v=G.values table turn in if color=turn then v.win else v.lose
 let cube variables assignment=inter(List.map(fun v->assertvar v (assignment v)) variables)
 let witness table turn states =
  let module S=(val table.G.states:G.Assignment) in
  let module F=Fen(B)(S) in
  Option.map(fun source->{source;move=None;destination=None;example=false}) (F.of_bdd ~turn states)
 let pick variables states =
  if empty states then None else
  let rest=ref states in
  Some(List.map(fun v->let low= !rest &&& assertfalse v in
    let b=empty low in rest:=if b then !rest &&& asserttrue v else low;v,b) variables)
 let move_witness source target turn relation example =
  let module S=(val source.G.states:G.Assignment) in
  let module D=(val target.G.states:G.Assignment) in
  match pick (S.variables Current @ D.variables Next) relation with
  | None->None
  | Some assignment ->
    let get v=List.assoc v assignment in
    let a=S.decode turn (List.map(fun v->v,get v)(S.variables Current)) in
    let b=D.decode (other turn) (List.map2(fun v n->v,get n)(D.variables Current)(D.variables Next)) in
    if not(G.is_valid a && G.is_valid b) || not(List.mem b (G.successors a)) then failwith "Témoin de coup incohérent";
    let module F=Fen(B)(S) in let module H=Fen(B)(D) in
    let source=Option.get(F.of_bdd ~turn (cube (S.variables Current)(S.assignment a))) in
    let destination=H.of_bdd ~turn:(other turn) (cube (D.variables Current)(D.assignment b)) in
    let m=M.move a b in
    let name s=Printf.sprintf "%c%d" (Char.chr(97+s mod 8))(1+s/8) in
    let promotion=match m.promotion with None->""|Some Queen->"q"|Some Rook->"r"|Some Bishop->"b"|Some Knight->"n"|_->"" in
    Some{source;destination;move=Some(name m.from_square ^ name m.to_square ^ promotion);example}
 let next target states =
  let module D=(val target.G.states:G.Assignment) in
  rename_variables (VarsMap.from_list(List.combine (D.variables Current)(D.variables Next))) states
 let targets m=List.sort_uniq compare (m::M.dependencies m)
 let before source turn target states=(G.transition source.G.material target.G.material).before turn states
 let pre source turn select=union(List.map(fun m->let d=lookup m in before source turn d (select d))(targets source.G.material))
 let bad_relation source turn domain select =
  List.find_map(fun m->let d=lookup m in
    let relation=inter[domain;(G.transition source.G.material m).relation turn;next d (select d)] in
    if empty relation then None else move_witness source d turn relation false)(targets source.G.material)
 let at table c p s=let module S=(val table.G.states:G.Assignment) in S.at Current c p (sq s)
 let geom_pair table c p d q predicate=union(List.init 64(fun a->at table c p a &&&
   union(List.filter_map(fun b->if predicate a b then Some(at table d q b) else None)(List.init 64 Fun.id))))
 let pawn_safe table color =
   let unsafe=geom_pair table color Pawn (other color) King (fun p k->distance p k<=1) in
   let protected=geom_pair table color Pawn color King (fun p k->distance p k<=1) in
   not' unsafe ||| protected
 let orient color s=if color=White then s else s lxor 56
 let key table color advanced =
   geom_pair table color Pawn color King (fun p k->let p=orient color p and k=orient color k in
     p mod 8>=1 && p mod 8<=6 && (if advanced then p/8>=4 else p/8<=3) &&
     abs(p mod 8-k mod 8)<=1 && (if advanced then k/8=p/8+1 || k/8=p/8+2 else k/8=p/8+2))
 let corner table color =geom_pair table color Pawn (other color) King(fun p k->
   let p=orient color p and k=orient color k in (p mod 8=0 || p mod 8=7) && k=56+p mod 8)
 (* Race game: attacking king fixed, only pawn pushes (including double step),
    defender chooses any legal king reply. Successful promotion is geometric. *)
 let race_cache=Hashtbl.create 4
 let race table color turn =
  let key_cache=(color,turn) in
  match Hashtbl.find_opt race_cache key_cache with Some b->b | None->
  let result=ref f in
  for ak=0 to 63 do
   let wins=pursuit ak in
   for p=8 to 55 do
    (* The whole file ahead must be free of the stationary attacking king. *)
    if not(ak mod 8=p mod 8 && ak/8>p/8) then begin
     let kings=ref [] in
     for dk=0 to 63 do
      if dk<>p && dk<>ak && distance ak dk>1 && wins p dk (turn=color) then
       kings:=at table (other color) King (orient color dk):: !kings
     done;
     if !kings<>[] then result:= !result ||| inter[at table color King (orient color ak);at table color Pawn (orient color p);union !kings]
    end
   done
  done;
  Hashtbl.add race_cache key_cache !result;!result
 let geometric rule table color turn =
  let v=G.values table turn in
  let safe=pawn_safe table color and no_pat=not' v.stalemate in
  let family=union(List.init 4(fun i->let x=i+2 in inter[
    at table color Pawn(orient color (24+x));at table color King(orient color (32+x));
    at table (other color) King(orient color (48+x))])) in
  let k03=inter[key table color false;safe;no_pat] and k04=inter[key table color true;safe;no_pat] in
  match rule.id with
  | "KPK-01"|"KPK-02"|"KPK-M01"->race table color turn
  | "KPK-03"->k03 | "KPK-04"->k04
  | "KPK-05"->safe &&& geom_pair table color Pawn color King(fun p k->
    let p=orient color p and k=orient color k in p/8=4 && p mod 8>=2 && p mod 8<=5 && k=p+8)
  | "KPK-06"|"KPK-M03"->family
  | "KPK-07"|"KPK-M04"->corner table color
  | "KPK-08"->inter[safe;no_pat;geom_pair table color Pawn color King(fun p k->
    let p=orient color p and k=orient color k in
    p/8>=4 && (p mod 8=0 || p mod 8=7) && k mod 8=(if p mod 8=0 then 1 else 6) && k/8>=6)]
  | "KPK-09"->geom_pair table color Pawn (other color) King(fun p k->
    let p=orient color p and k=orient color k in
    let pushes=7-p/8-(if p/8=1 then 1 else 0) in
    distance k (56+p mod 8)<=pushes+(if turn<>color then 1 else 0))
  | "KPK-10"->geom_pair table color King (other color) King(fun a b->
    (a mod 8=b mod 8 && abs(a/8-b/8)=2) || (a/8=b/8 && abs(a mod 8-b mod 8)=2))
  | "MIN-03"|"KBBK-01" ->
    let same=union(List.init 2(fun parity_value->
      (* Identical bishop slots are unordered; constrain all bishops via occupancy. *)
      inter(List.filter_map(fun s->if parity s<>parity_value then Some(not'(at table color Bishop s)) else None)(List.init 64 Fun.id)))) in
    if rule.id="MIN-03" then same else not' same
  | "BKP-01"->corner table color &&& geom_pair table color Pawn color Bishop(fun p b->
    parity (orient color (56+(orient color p mod 8)))<>parity b)
  | _->t
 let distance_set table turn winning d =
   let layer=G.at_most table turn d in if winning then layer.G.Solver.winning else layer.losing
 let run rule table color turn =
  let started=Unix.gettimeofday() in
  let module S=(val table.G.states:G.Assignment) in
  let v=G.values table turn in
  if not table.report.complete then failwith "Table incomplète";
  let domain=ref(v.valid &&& geometric rule table color turn) in
  let bad=ref f and detail=ref "" and evidence=ref None and existence_failed=ref false in
  if rule.dtm then begin
    let coverage=G.at_most table turn max_int in
    if not(equals coverage.winning v.win && equals coverage.losing v.lose) then
      failwith "Distances incomplètes : aucune preuve possible"
  end;
  let winning=winner table color turn in
  let preserve d=winner d color (other turn) in
  let nonterminal=lazy (not'(v.mate ||| v.stalemate ||| v.dead) &&&
    pre table turn (fun d->(G.values d (other turn)).valid)) in
  let require target=bad:= !domain &&& not' target in
  let relation_failure select =
    let bad_sources=pre table turn select in
    bad:= !domain &&& bad_sources;
    if not(empty !bad) then evidence:=bad_relation table turn !domain select in
  let is_bound=List.find_opt(fun(id,_,_,_)->id=rule.id) bounds in
  (match is_bound with
  | Some(_,_,_,limit)->
    domain:= !domain &&& winning;
    let remaining=ref !domain and d=ref 0 and maximum=ref(-1) and last=ref f in
    while not(empty !remaining) do
      let layer= !remaining &&& distance_set table turn (turn=color) !d in
      if not(empty layer) then (maximum:= !d;last:=layer);
      remaining:= !remaining &&& not' layer;incr d
    done;
    let maximum_moves=(!maximum+1)/2 in
    detail:=Printf.sprintf "Maximum exhaustif : %d demi-coups, soit %d coups du gagnant ; borne annoncée : %d. Mat à zéro." !maximum maximum_moves limit;
    require (distance_set table turn (turn=color) (2*limit));
    (* For the winning turn, 2N is even and the largest winning layer is 2N−1. *)
    if maximum_moves<>limit && empty !bad then begin
      existence_failed:=true;
      detail:= !detail ^ " Borne non atteinte : échec de l’affirmation d’existence ; le témoin est celui du maximum mesuré, pas un contre-exemple positionnel.";
      evidence:=Option.map(fun w->{w with example=true})(witness table turn !last)
    end else if empty !bad then
      evidence:=Option.map(fun w->{w with example=true})(witness table turn !last)
  | None -> match rule.id with
  | "MIN-01"|"MIN-02"|"MIN-03"|"BKP-01"|"KPK-07"|"KPK-09"->require v.draw
  | "KPK-06"->require(if turn=color then v.draw else winning)
  | "KPK-M01"->
    let good=union(List.map(fun m->let d=lookup m in
      let target=preserve d &&& (if m=table.material then race d color (other turn) else t) in
      let arc=G.transition table.material m in
      let pushed=arc.relation turn &&& next d target &&&
        (* A pawn move changes its occupied square or promotes it. *)
        union(List.init 64(fun p->at table color Pawn p &&&
          not'(let module D=(val d.states:G.Assignment) in D.at Next color Pawn(sq p)))) in
      remove_variables(VarsSet.from_list (let module D=(val d.states:G.Assignment) in D.variables Next)) pushed)
      (targets table.material)) in require good
  | "KPK-M02"->
    let prescribed d =if d.G.material<>table.material then f else
      inter[(key d color false ||| key d color true);pawn_safe d color;not' (G.values d (other turn)).stalemate] in
    (* Restrict to king moves by requiring that the pawn square stays fixed. *)
    let arc=G.transition table.material table.material in
    let king_relation=arc.relation turn &&& union(List.init 64(fun p->
      at table color Pawn p &&& S.at Next color Pawn(sq p))) in
    let prescribed_relation=king_relation &&& next table(prescribed table) in
    domain:=v.valid &&& remove_variables(VarsSet.from_list(S.variables Next)) prescribed_relation;
    let faulty=prescribed_relation &&& next table(not'(preserve table)) &&& !domain in
    bad:=remove_variables(VarsSet.from_list(S.variables Next)) faulty;
    if not(empty faulty) then evidence:=move_witness table table turn faulty false
  | "KPK-M03"->
    relation_failure(fun d->not'(pre d (other turn)(fun e->winner e color turn)))
  | "KPK-M04"->domain:=inter[!domain;v.draw;Lazy.force nonterminal];require(pre table turn(fun d->(G.values d (other turn)).draw))
  | "WDL-01"->domain:=inter[!domain;winning;Lazy.force nonterminal];require(pre table turn preserve)
  | "WDL-02"->domain:=inter[!domain;v.draw;Lazy.force nonterminal];require(pre table turn(fun d->(G.values d (other turn)).draw))
  | "DTM-01"|"DTM-02"|"KPK-M05"->
    let win_turn=rule.id<>"DTM-02" in
    domain:=inter[!domain;(if win_turn then v.win else v.lose);Lazy.force nonterminal];
    let remaining=ref !domain and d=ref 1 in
    while not(empty !remaining) do
      let layer= !remaining &&& distance_set table turn win_turn !d in
      if not(empty layer) then begin
        let optimal target=distance_set target (other turn) (not win_turn) (!d-1) &&&
          not'(distance_set target (other turn) (not win_turn) (!d-2)) in
        let too_short target=distance_set target (other turn) (not win_turn) (!d-2) in
        let has_optimal=pre table turn optimal in
        let violating=if win_turn then pre table turn too_short
          else pre table turn(fun target->not'(distance_set target (other turn) true (!d-1))) in
        let bad_layer=layer &&& (not' has_optimal ||| violating) in
        bad:= !bad ||| bad_layer;
        if (match !evidence with None->true | Some w->w.example) && not(empty(layer &&& violating)) then
          evidence:=bad_relation table turn layer (if win_turn then too_short else fun target->not'(distance_set target (other turn) true (!d-1)));
        if rule.id="KPK-M05" && !evidence=None then begin
          let suboptimal target=preserve target &&& not'(distance_set target (other turn) false (!d-1)) in
          evidence:=Option.map(fun w->{w with example=true})(bad_relation table turn layer suboptimal)
        end
      end;
      remaining:= !remaining &&& not' layer;incr d
    done;
    if rule.id="KPK-M05" then detail:="La partition vérifie l’absence de coup gagnant de distance < d−1 et l’existence d’un optimum ; les autres coups gagnants ont distance > d−1. Un exemple sous-optimal éventuel est distinct d’une violation."
  | _->require winning);
  let count=B.count (S.variables Current) !domain in
  let status=if count=0 then Empty else if empty !bad && not !existence_failed then Valid else Counterexample in
  if not(empty !bad) && (match !evidence with None->true | Some w->w.example) then
    evidence:=witness table turn !bad;
  {rule;color;turn;material=table.material;domain=count;status;seconds=Unix.gettimeofday()-.started;
   detail=Printf.sprintf "%d position(s) dans l’ensemble fautif. %s" (B.count (S.variables Current) !bad) !detail;witness= !evidence}
end

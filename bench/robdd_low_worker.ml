module V = struct
  type t = int
  let compare a b=Int.compare b a
  let equal=Int.equal
  let pp=Format.pp_print_int
  let index=Fun.id
end

module Run (B : Robdds.Intf.S with type var=int) = struct
  open B
  let build random =
    let rec make i =
      if i<0 then if Random.State.bool random then t else f
      else
        let x=asserttrue i in
        (x &&& make (i-1)) ||| (not' x &&& make (i-1)) in
    Array.init 64 (fun _->make 5)

  let run iterations =
    let leaves=build (Random.State.make [|42|]) in
    let extend from through =
      let level=ref leaves in
      for i=6 to through do
        let prior= !level and x=asserttrue i in
        level:=Array.init 64 (fun j->
          (x &&& prior.((3*j+from+i) land 63)) |||
          (not' x &&& prior.((5*j+i+1) land 63)))
      done;
      !level in
    let set=VarsSet.from_list [0;2;4] and moves=VarsMap.from_list [1,0;3,2;5,4] in
    let cases=["leaf",leaves,leaves;
               "mixed6",leaves,extend 2 6;"mixed9",leaves,extend 3 9;
               "mixed10",leaves,extend 4 10;
               "binary9",extend 1 9,extend 5 9;
               "deep",extend 2 15,extend 4 15] in
    let measure name workload mode apply left right =
      let iterations=if workload="deep" then max 32 (iterations/50) else iterations in
      let loop count =
        for i=0 to count-1 do
          let a,b=if mode="repeated" then 0,7 else (i lsr 6) land 63,i land 63 in
          ignore(Sys.opaque_identity (apply left.(a) right.(b)))
        done in
      Gc.full_major ();
      loop (min iterations 256);
      let start=Unix.gettimeofday () in
      loop iterations;
      let elapsed=Unix.gettimeofday()-.start in
      Printf.printf "%s,%s,%s,%.3f\n%!" name workload mode (elapsed*.1e9/.float iterations) in
    List.iter (fun (workload,left,right)->
      List.iter(fun (name,apply)->
        List.iter(fun mode->measure name workload mode apply left right)["repeated";"varied"])
        ["and",(&&&);"exists",and_exists set;"flip",and_exists_flip set moves])cases
end

let () =
  let iterations=int_of_string Sys.argv.(2) in
  match Sys.argv.(1) with
  | "table"->let module Bench=Run(Robdds.Table.Make(V)) in Bench.run iterations
  | "c68mt"->
    let module Config=struct let workers=1 let segments=16 end in
    let module Native=Robdds.C68MT.Make(Config)(V) in
    let module Bench=Run(Native) in
    Bench.run iterations
  | _->invalid_arg "expected table or c68mt"

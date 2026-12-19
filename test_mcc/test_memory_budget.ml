open Lib_mcc
module B = Robdds.Table.Make(Symbolic.V)
let () =
  let mib=1024*1024 in
  let shared_reads=ref 0 in
  let shared ()=incr shared_reads;2048*mib in
  let rss ()=13*mib in
  let local=Property_schedule.memory_sampler ~resident:rss ~cgroup:None in
  assert(local ()=13*mib && !shared_reads=0);
  let dedicated=Property_schedule.memory_sampler ~resident:rss ~cgroup:(Some shared) in
  assert(dedicated ()=2048*mib && !shared_reads=1);
  let low=Property_schedule.memory_sampler ~resident:rss ~cgroup:(Some(fun()->mib)) in
  assert(low ()=13*mib);
  B.with_budget ~memory_used:local ~memory:(128*mib) ~check:ignore (fun()->());
  (match B.with_budget ~memory_used:dedicated ~memory:(128*mib) ~check:ignore (fun()->()) with
   | exception Out_of_memory->()
   | ()->assert false);
  (* The actual inherited parent cgroup must not affect an empty calculation. *)
  Unix.putenv "MCC_MEMORY_CGROUP" "";
  B.with_budget ~memory_used:(Property_schedule.memory_reader ())
    ~memory:(128*mib) ~check:ignore (fun()->())

exception Budget = Early_common.Budget
exception Finished = Early_common.Finished

type phase = Early_global.phase = { entry : string; separator : string; after : Petri.t }

let within = Early_common.within
let walks = Early_common.walks
let stable_changes = Early_common.stable_changes
let directed_deadlock = Early_common.directed_deadlock
let fireability_preference = Early_common.fireability_preference
let ctl_lassos = Early_ctl.ctl_lassos
let ctl_prefix = Early_ctl.ctl_prefix
let target = Early_ctl.target
let observer = Early_ctl.observer
let total_bound = Early_global.total_bound
let group_targets = Early_global.group_targets
let global_exam = Early_global.global_exam
let initial_phase = Early_global.initial_phase
let state_space = Early_global.state_space
let absorbing_ltl = Early_ltl_witness.absorbing_ltl
let ltl_holds = Early_ltl_witness.ltl_holds
let short_ltl_witnesses = Early_ltl_witness.short_ltl_witnesses
let ltl_prefix = Early_ltl_witness.ltl_prefix
let targeted_ltl_witnesses = Early_ltl_witness.targeted_ltl_witnesses
let replay_ltl_cycle = Early_ltl_witness.replay_ltl_cycle
let ltl_recurrence_witnesses = Early_ltl_witness.ltl_recurrence_witnesses
let ltl = Early_ltl.ltl

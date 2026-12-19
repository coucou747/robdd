include Symbolic_layout

module Make (B : Robdds.Intf.S with type var = int) = struct
  module Arithmetic_impl = Symbolic_arithmetic.Make(B)
  module Witness_impl = Symbolic_witness.Make(B)
  module Model_impl = Symbolic_model.Make(B)
  include Model_impl
  module Image = Symbolic_image.Make(B)
  type bfs_profile = Image.bfs_profile
  type preimage_progress = Image.preimage_progress
  include Symbolic_phase_types.Make(B)
  module Model = struct
    include Symbolic_model.Make(B)
    include Symbolic_witness.Make(B)
    let decode = Image.decode
    let token_sum_domain = Arithmetic_impl.token_sum_domain
  end
  module Compile = Symbolic_prepare.Make(B)
  module Relations_impl = Symbolic_relations.Make(B)
  module Explore = struct
    include Symbolic_explore.Make(B)
    let overlap_groups = Relations_impl.overlap_groups
    let check_overflow = Image.check_overflow
  end
  module Phase = struct
    include Symbolic_phase.Make(B)
    let specialize_phase = Compile.specialize_phase
    let project_phase = Compile.project_phase
  end
  module Arithmetic = struct
    include Symbolic_arithmetic.Make(B)
    let bits_le = Witness_impl.bits_le
    let add_bits = Witness_impl.add_bits
    let multiply_bits = Witness_impl.multiply_bits
    let all = Model_impl.all
    let any = Model_impl.any
  end
  module Witness = Symbolic_witness.Make(B)
  module Diagnostics = struct
    include Symbolic_model.Make(B)
    include Symbolic_image.Make(B)
    let metrics_json = Explore.metrics_json
  end
end

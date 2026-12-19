(* The native manager and fixtures are shared by all test groups. *)
let () =
  Mcc_test_pt.run ();
  Mcc_test_properties.run ();
  Mcc_test_reductions.run ();
  Mcc_test_exploration.run ();
  Mcc_test_bounds.run ();
  Mcc_test_colored.run ();
  Mcc_test_symmetry.run ()

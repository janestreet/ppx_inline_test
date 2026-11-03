(* Checks that [Ppx_inline_test_lib.get_current_test] returns the description of the test
   whose body is currently running, and [Null] outside of tests. *)

(* Module-init code runs outside any test. *)
let () = assert (Ppx_inline_test_lib.get_current_test () = Null)

let%test "current_test matches running test" =
  match Ppx_inline_test_lib.get_current_test () with
  | Null -> false
  | This { description; filename; line_number; start_pos; end_pos } ->
    String.equal description "current_test matches running test"
    && String.ends_with ~suffix:"current_test.ml" filename
    && line_number = 7
    && start_pos = 0
    && end_pos = 377
;;

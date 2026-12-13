(** Tests for the editor model of [example/editor.ml]: user actions are refined
    into the discrete [user] event at given times, and the resulting [text] is
    observed at given times. *)

open Editor

let text_t =
  let module M = struct
    type t = string * string

    let equal (l, r) (l', r') = l = l' && r = r'

    let pp fmt (l, r) = Format.fprintf fmt "@[@<20>%s|@<20>%s@]" l r
  end in
  (module M : Alcotest.TESTABLE with type t = M.t)

let refine time action = Bttfrp.refine user (Bttfrp.Time.of_int time) action

let observe time = Bttfrp.observe ~produce:false text (Bttfrp.Time.of_int time)

let basic_refine_list =
  [ (0, Insert "12345"); (1, Left 3); (2, Del 2); (3, Nothing); (4, Right 4) ]

let basic_time_list = [ 0; 1; 2; 3; 4 ]

let basic_expected_list =
  [ ("12345", ""); ("12", "345"); ("", "345"); ("", "345"); ("345", "") ]

let observe_2_refine_list =
  [
    (0, Insert "12345");
    (0, Insert "ABCDEFGHIJ");
    (1, Left 2);
    (1, Left 4);
    (2, Del 2);
    (2, Del 4);
    (3, Nothing);
    (3, Nothing);
    (4, Right 2);
    (4, Right 4);
  ]

let observe_2_time_list = [ 0; 0; 1; 1; 2; 2; 3; 3; 4; 4 ]

let observe_2_expected_list =
  [
    ("12345", "");
    ("ABCDEFGHIJ", "");
    ("ABCDEFGH", "IJ");
    ("ABCDEF", "GHIJ");
    ("ABCD", "GHIJ");
    ("AB", "GHIJ");
    ("AB", "GHIJ");
    ("AB", "GHIJ");
    ("ABGH", "IJ");
    ("ABGHIJ", "");
  ]

(* When every refine happens before any observe, the last action refined at
   a given time wins for that time. *)
let observe_2_expected_then_list =
  [
    ("ABCDEFGHIJ", "");
    ("ABCDEFGHIJ", "");
    ("ABCDEF", "GHIJ");
    ("ABCDEF", "GHIJ");
    ("AB", "GHIJ");
    ("AB", "GHIJ");
    ("AB", "GHIJ");
    ("AB", "GHIJ");
    ("ABGHIJ", "");
    ("ABGHIJ", "");
  ]

let not_inline_refine_list =
  [
    (0, Insert "ABCD"); (6, Insert "1234"); (2, Left 2); (8, Right 5); (4, Del 1);
  ]

let not_inline_time_order_list = [ 1; 3; 5; 7; 9 ]

let not_inline_expected_order_continue_list =
  [
    ("ABCD", ""); ("ABCD", ""); ("AB", "CD"); ("AB1234", "CD"); ("A1234CD", "");
  ]

let not_inline_expected_order_then_list =
  [ ("ABCD", ""); ("AB", "CD"); ("A", "CD"); ("A1234", "CD"); ("A1234CD", "") ]

let not_inline_time_same_order_list = [ 1; 7; 3; 9; 5 ]

let not_inline_expected_same_order_continue_list =
  [
    ("ABCD", ""); ("ABCD1234", ""); ("AB", "CD"); ("AB1234CD", ""); ("A", "CD");
  ]

let not_inline_expected_same_order_then_list =
  [ ("ABCD", ""); ("A1234", "CD"); ("AB", "CD"); ("A1234CD", ""); ("A", "CD") ]

let not_inline_time_no_order_list = [ 7; 3; 9; 1; 5 ]

let not_inline_expected_no_order_continue_list =
  [
    ("ABCD", "");
    (* 7 *)
    ("ABCD", "");
    (* 3 *)
    ("AB1234", "CD");
    (* 9 *)
    ("ABCD", "");
    (* 1 *)
    ("A", "CD") (* 5 *);
  ]

let not_inline_expected_no_order_then_list =
  [
    ("A1234", "CD");
    (* 7 *)
    ("AB", "CD");
    (* 3 *)
    ("A1234CD", "");
    (* 9 *)
    ("ABCD", "");
    (* 1 *)
    ("A", "CD") (* 5 *);
  ]

let refine_and_observe_case name refine_list time_list expected_list =
  Alcotest.test_case (name ^ " refine and observe") `Quick (fun () ->
      empty_all ();
      let given_list =
        Test.refine_and_observe ~refine ~observe ~refine_list ~time_list
      in
      Alcotest.(check (list text_t)) name expected_list given_list)

let refine_then_observe_case name refine_list time_list expected_list =
  Alcotest.test_case (name ^ " refine then observe") `Quick (fun () ->
      empty_all ();
      let given_list =
        Test.refine_then_observe ~refine ~observe ~refine_list ~time_list
      in
      Alcotest.(check (list text_t)) name expected_list given_list)

let both_cases name refine_list time_list expected_continue expected_then =
  [
    refine_and_observe_case name refine_list time_list expected_continue;
    refine_then_observe_case name refine_list time_list expected_then;
  ]

let tests =
  both_cases
    "basic"
    basic_refine_list
    basic_time_list
    basic_expected_list
    basic_expected_list
  @ both_cases
      "observe 2"
      observe_2_refine_list
      observe_2_time_list
      observe_2_expected_list
      observe_2_expected_then_list
  @ both_cases
      "not inline time order"
      not_inline_refine_list
      not_inline_time_order_list
      not_inline_expected_order_continue_list
      not_inline_expected_order_then_list
  @ both_cases
      "not inline time same order"
      not_inline_refine_list
      not_inline_time_same_order_list
      not_inline_expected_same_order_continue_list
      not_inline_expected_same_order_then_list
  @ both_cases
      "not inline time no order"
      not_inline_refine_list
      not_inline_time_no_order_list
      not_inline_expected_no_order_continue_list
      not_inline_expected_no_order_then_list

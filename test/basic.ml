module Time = Bttfrp.Time

let refine event time occ = Bttfrp.refine event (Time.of_int time) occ

let observe ~event_name event time =
  try Bttfrp.observe ~produce:false event (Time.of_int time)
  with Not_found ->
    Alcotest.failf "event %s failed to be observed at time %d" event_name time

let check_refine_and_observe ~refined_event ~event_name ~observed_event ~refine
    ~observe ~time_occ_list ~tested_time_list ~expected_list
    ~expected_interval_list =
  [
    Test.test_refine_and_observe
      ~name:"occurence"
      ~occ_encoding:Alcotest.int
      ~refine:(refine refined_event)
      ~refine_list:time_occ_list
      ~observe:(observe ~event_name observed_event)
      ~time_list:tested_time_list
      ~expected_list;
    Test.test_refine_and_observe
      ~name:"valid interval"
      ~occ_encoding:Alcotest.(list (pair int bool))
      ~refine:(refine refined_event)
      ~observe:(fun time ->
        ignore (observe ~event_name observed_event time);
        List.rev (Bttfrp.get_interval_list observed_event))
      ~refine_list:time_occ_list
      ~time_list:tested_time_list
      ~expected_list:expected_interval_list;
  ]

let check_refine_then_observe ~refined_event ~event_name ~observed_event ~refine
    ~observe ~time_occ_list ~tested_time_list ~expected_list
    ~expected_interval_list =
  [
    Test.test_refine_then_observe
      ~name:"occurence"
      ~occ_encoding:Alcotest.int
      ~refine_list:time_occ_list
      ~refine:(refine refined_event)
      ~observe:(observe ~event_name observed_event)
      ~time_list:tested_time_list
      ~expected_list;
    Test.test_refine_then_observe
      ~name:"valid interval"
      ~occ_encoding:Alcotest.(list (pair int bool))
      ~refine:(refine refined_event)
      ~observe:(fun time ->
        ignore (observe ~event_name observed_event time);
        List.rev (Bttfrp.get_interval_list observed_event))
      ~refine_list:time_occ_list
      ~time_list:tested_time_list
      ~expected_list:expected_interval_list;
  ]

let check_both_test_case ?(refine = refine) ?(observe = observe) ~create_event
    ~time_occ_list ~event_name ~tested_time_list ~expected_list
    ~expected_interval_list () =
  let (refined_event, observed_event) = create_event () in
  check_refine_and_observe
    ~refine
    ~observe
    ~refined_event
    ~event_name
    ~observed_event
    ~time_occ_list
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
  @
  let (refined_event, observed_event) = create_event () in
  check_refine_then_observe
    ~refined_event
    ~event_name
    ~observed_event
    ~refine
    ~time_occ_list
    ~observe
    ~tested_time_list
    ~expected_list
    ~expected_interval_list

let test_primitive_discrete () =
  let create_event () =
    let event = Bttfrp.Discrete.create () in
    (event, event)
  in
  let name = "primitive discrete" in
  let time_occ_list = [ (0, 0); (10, 10); (20, 20); (30, 30) ] in
  let tested_time_list = [ 0; 10; 20; 30 ] in
  let expected_list = [ 0; 10; 20; 30 ] in
  let expected_interval_list = [ []; []; []; [] ] in
  check_both_test_case
    ~create_event
    ~event_name:name
    ~time_occ_list
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
    ()

let test_primitive_continuous () =
  let create_event () =
    let event = Bttfrp.Continuous.create () in
    (event, event)
  in
  let name = "primitive continuous" in
  let time_occ_list = [ (0, 0); (10, 10); (20, 20); (30, 30) ] in
  let tested_time_list = [ 5; 15; 25; 35 ] in
  let expected_list = [ 0; 10; 20; 30 ] in
  let expected_interval_list = [ []; []; []; [] ] in
  check_both_test_case
    ~create_event
    ~event_name:name
    ~time_occ_list
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
    ()

let test_map_discrete () =
  let create_event () =
    let refined_event = Bttfrp.Discrete.create () in
    let observed_event =
      Bttfrp.Discrete.map ~f:(fun x -> x + 5) refined_event
    in
    (refined_event, observed_event)
  in
  let event_name = "map discrete" in
  let time_occ_list = [ (0, 0); (10, 10); (20, 20); (30, 30) ] in
  let tested_time_list = [ 0; 10; 20; 30 ] in
  let expected_list = [ 5; 15; 25; 35 ] in
  let expected_interval_list =
    [
      [ (0, true); (1, false) ];
      [ (0, true); (1, false); (10, true); (11, false) ];
      [
        (0, true); (1, false); (10, true); (11, false); (20, true); (21, false);
      ];
      [
        (0, true);
        (1, false);
        (10, true);
        (11, false);
        (20, true);
        (21, false);
        (30, true);
        (31, false);
      ];
    ]
  in
  check_both_test_case
    ~create_event
    ~event_name
    ~refine
    ~time_occ_list
    ~observe
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
    ()

let test_map2_discrete () =
  let create_event () =
    let refined_event = Bttfrp.Discrete.create () in
    let maped_event = Bttfrp.Discrete.map ~f:(fun x -> x * x) refined_event in
    let observed_event =
      Bttfrp.Discrete.map2 ~f:( + ) refined_event maped_event
    in
    (refined_event, observed_event)
  in
  let event_name = "map2 discrete" in
  let time_occ_list = [ (0, 0); (2, 2); (4, 4) ] in
  let tested_time_list = [ 0; 2; 4 ] in
  let expected_list = [ 0; 6; 20 ] in
  let expected_interval_list =
    [
      [ (0, true); (1, false) ];
      [ (0, true); (1, false); (2, true); (3, false) ];
      [ (0, true); (1, false); (2, true); (3, false); (4, true); (5, false) ];
    ]
  in
  check_both_test_case
    ~create_event
    ~event_name
    ~time_occ_list
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
    ()

let test_map_continuous () =
  let create_event () =
    let refined_event = Bttfrp.Continuous.create () in
    let observed_event =
      Bttfrp.Continuous.map ~f:(fun x -> x + 5) refined_event
    in
    (refined_event, observed_event)
  in
  let event_name = "map continous" in
  let time_occ_list = [ (0, 0); (10, 10); (20, 20); (30, 30) ] in
  let tested_time_list = [ 5; 15; 25; 35 ] in
  let expected_list = [ 5; 15; 25; 35 ] in
  let expected_interval_list =
    [
      [ (0, true); (6, false) ];
      [ (0, true); (6, false); (10, true); (16, false) ];
      [
        (0, true); (6, false); (10, true); (16, false); (20, true); (26, false);
      ];
      [
        (0, true);
        (6, false);
        (10, true);
        (16, false);
        (20, true);
        (26, false);
        (30, true);
        (36, false);
      ];
    ]
  in
  check_both_test_case
    ~create_event
    ~event_name
    ~refine
    ~time_occ_list
    ~observe
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
    ()

let test_complete () =
  let create_event () =
    let refined_event = Bttfrp.Discrete.create () in
    let observed_event = Bttfrp.Continuous.complete refined_event in
    (refined_event, observed_event)
  in
  let event_name = "complete continuous" in
  let time_occ_list = [ (0, 0); (10, 10); (20, 20); (30, 30) ] in
  let tested_time_list = [ 5; 15; 25; 35 ] in
  let expected_list = [ 0; 10; 20; 30 ] in
  let expected_interval_list =
    [
      [ (0, true); (6, false) ];
      [ (0, true); (6, false); (10, true); (16, false) ];
      [
        (0, true); (6, false); (10, true); (16, false); (20, true); (26, false);
      ];
      [
        (0, true);
        (6, false);
        (10, true);
        (16, false);
        (20, true);
        (26, false);
        (30, true);
        (36, false);
      ];
    ]
  in
  check_both_test_case
    ~create_event
    ~event_name
    ~refine
    ~time_occ_list
    ~observe
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
    ()

let test_map2_continuous () =
  let create_event () =
    let refined_event = Bttfrp.Continuous.create () in
    let maped_event = Bttfrp.Continuous.map ~f:(fun x -> x * x) refined_event in
    let observed_event =
      Bttfrp.Continuous.map2 ~f:( + ) refined_event maped_event
    in
    (refined_event, observed_event)
  in
  let event_name = "map2 continuous" in
  let time_occ_list = [ (0, 0); (2, 2); (4, 4) ] in
  let tested_time_list = [ 1; 3; 5 ] in
  let expected_list = [ 0; 6; 20 ] in
  let expected_interval_list =
    [
      [ (0, true); (2, false) ];
      [ (0, true); (4, false) ];
      [ (0, true); (6, false) ];
    ]
  in
  check_both_test_case
    ~create_event
    ~event_name
    ~refine
    ~time_occ_list
    ~observe
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
    ()

let test_fix_continuous () =
  let create_event () =
    let refined_event = Bttfrp.Continuous.create () in
    let (fibo, _) =
      Bttfrp.Continuous.fix ~fix_f:(fun event ->
          let previous_event = Bttfrp.Continuous.previous ~origin:1 event in
          let previous_event2 =
            Bttfrp.Continuous.previous ~origin:0 previous_event
          in
          let fibo_event =
            Bttfrp.Continuous.map2
              ~f:(fun x y -> x + y)
              previous_event
              previous_event2
          in
          (fibo_event, ()))
    in
    (refined_event, fibo)
  in
  let event_name = "fix continuous" in
  let time_occ_list =
    (* empty list needed because we need the refined_list to be the same size as expected_list *)
    [
      (0, 0);
      (0, 0);
      (0, 0);
      (0, 0);
      (0, 0);
      (0, 0);
      (0, 0);
      (0, 0);
      (0, 0);
      (0, 0);
      (0, 0);
      (0, 0);
    ]
  in
  let tested_time_list = [ 0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 11 ] in
  let expected_list = [ 1; 2; 3; 5; 8; 13; 21; 34; 55; 89; 144; 233 ] in
  let expected_interval_list =
    [
      [ (0, false) ];
      [ (0, true); (1, false) ];
      [ (0, true); (2, false) ];
      [ (0, true); (3, false) ];
      [ (0, true); (4, false) ];
      [ (0, true); (5, false) ];
      [ (0, true); (6, false) ];
      [ (0, true); (7, false) ];
      [ (0, true); (8, false) ];
      [ (0, true); (9, false) ];
      [ (0, true); (10, false) ];
      [ (0, true); (11, false) ];
    ]
  in
  check_both_test_case
    ~create_event
    ~event_name
    ~refine:(fun _event _time _occ -> ())
    ~time_occ_list
    ~observe
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
    ()

let test_constant_continuous () =
  let event = Bttfrp.Continuous.constant 42 in
  let observed time =
    Bttfrp.observe ~produce:false event (Bttfrp.Time.of_int time)
  in
  [
    Test.test_observed_list
      ~case_name:"constant continuous"
      ~given_list:(List.map observed [ 0; 5; 10; 100 ])
      ~expected_list:[ 42; 42; 42; 42 ]
      ~occ_encoding:Alcotest.int;
    Alcotest.test_case "constant is not primitive" `Quick (fun () ->
        let raised =
          try
            Bttfrp.refine event (Bttfrp.Time.of_int 0) 0;
            false
          with Bttfrp.Not_primitive -> true
        in
        Alcotest.(check bool) "raises Not_primitive" true raised);
  ]

let test_merge_discrete () =
  let create_event () =
    let refined_event = Bttfrp.Discrete.create () in
    let maped_event = Bttfrp.Discrete.map ~f:(fun x -> x + 1) refined_event in
    let observed_event = Bttfrp.Discrete.merge refined_event maped_event in
    (refined_event, observed_event)
  in
  let event_name = "merge discrete" in
  let time_occ_list = [ (0, 0); (2, 2); (4, 4) ] in
  let tested_time_list = [ 0; 2; 4 ] in
  let expected_list = [ 0; 2; 4 ] in
  let expected_interval_list =
    [
      [ (0, true); (1, false) ];
      [ (0, true); (1, false); (2, true); (3, false) ];
      [ (0, true); (1, false); (2, true); (3, false); (4, true); (5, false) ];
    ]
  in
  check_both_test_case
    ~create_event
    ~event_name
    ~time_occ_list
    ~tested_time_list
    ~expected_list
    ~expected_interval_list
    ()

let test_filter_discrete () =
  let refined_event = Bttfrp.Discrete.create () in
  let observed =
    Bttfrp.Discrete.filter ~f:(fun x -> x mod 2 = 0) refined_event
  in
  List.iter
    (fun (t, v) -> Bttfrp.refine refined_event (Bttfrp.Time.of_int t) v)
    [ (0, 0); (1, 1); (2, 2); (3, 3); (4, 4) ];
  let obs t =
    Bttfrp.observe_opt ~produce:false observed (Bttfrp.Time.of_int t)
  in
  [
    Test.test_observed_list
      ~case_name:"filter values"
      ~given_list:[ obs 0; obs 1; obs 2; obs 3; obs 4 ]
      ~expected_list:[ Some 0; None; Some 2; None; Some 4 ]
      ~occ_encoding:Alcotest.(option int);
  ]

let test_observe_opt () =
  let event = Bttfrp.Discrete.create () in
  Bttfrp.refine event (Bttfrp.Time.of_int 0) 7;
  let obs t = Bttfrp.observe_opt ~produce:false event (Bttfrp.Time.of_int t) in
  [
    Test.test_observed_list
      ~case_name:"observe_opt"
      ~given_list:[ obs 0; obs 5 ]
      ~expected_list:[ Some 7; None ]
      ~occ_encoding:Alcotest.(option int);
  ]

let test_merge_continuous () =
  let e1 = Bttfrp.Continuous.create () in
  let e2 = Bttfrp.Continuous.create () in
  let merged = Bttfrp.Continuous.merge e1 e2 in
  Bttfrp.refine e1 (Bttfrp.Time.of_int 0) 1;
  Bttfrp.refine e2 (Bttfrp.Time.of_int 2) 2;
  let obs t = Bttfrp.observe ~produce:false merged (Bttfrp.Time.of_int t) in
  [
    Test.test_observed_list
      ~case_name:"merge continuous"
      ~given_list:[ obs 0; obs 1; obs 2; obs 3 ]
      ~expected_list:[ 1; 1; 2; 2 ]
      ~occ_encoding:Alcotest.int;
  ]

let test_filter_continuous () =
  let refined_event = Bttfrp.Continuous.create () in
  let observed = Bttfrp.Continuous.filter ~f:(fun x -> x >= 2) refined_event in
  List.iter
    (fun (t, v) -> Bttfrp.refine refined_event (Bttfrp.Time.of_int t) v)
    [ (0, 1); (2, 2); (4, 3) ];
  let obs t =
    Bttfrp.observe_opt ~produce:false observed (Bttfrp.Time.of_int t)
  in
  [
    Test.test_observed_list
      ~case_name:"filter continuous"
      ~given_list:[ obs 0; obs 1; obs 2; obs 3; obs 4; obs 5 ]
      ~expected_list:[ None; None; Some 2; Some 2; Some 3; Some 3 ]
      ~occ_encoding:Alcotest.(option int);
  ]

let test_switch_discrete () =
  let outer = Bttfrp.Discrete.create () in
  let inner1 = Bttfrp.Discrete.create () in
  let inner2 = Bttfrp.Discrete.create () in
  let switched = Bttfrp.Discrete.switch outer in
  Bttfrp.refine outer (Bttfrp.Time.of_int 0) inner1;
  Bttfrp.refine inner1 (Bttfrp.Time.of_int 1) 10;
  Bttfrp.refine outer (Bttfrp.Time.of_int 2) inner2;
  Bttfrp.refine inner2 (Bttfrp.Time.of_int 3) 20;
  let obs t =
    Bttfrp.observe_opt ~produce:false switched (Bttfrp.Time.of_int t)
  in
  [
    Test.test_observed_list
      ~case_name:"switch discrete"
      ~given_list:[ obs 0; obs 1; obs 2; obs 3 ]
      ~expected_list:[ None; Some 10; None; Some 20 ]
      ~occ_encoding:Alcotest.(option int);
  ]

let test_switch_continuous () =
  let outer = Bttfrp.Discrete.create () in
  let inner1 = Bttfrp.Continuous.create () in
  let inner2 = Bttfrp.Continuous.create () in
  let switched = Bttfrp.Continuous.switch outer in
  Bttfrp.refine inner1 (Bttfrp.Time.of_int 0) 1;
  Bttfrp.refine outer (Bttfrp.Time.of_int 0) inner1;
  Bttfrp.refine inner2 (Bttfrp.Time.of_int 3) 7;
  Bttfrp.refine outer (Bttfrp.Time.of_int 2) inner2;
  let obs t = Bttfrp.observe ~produce:false switched (Bttfrp.Time.of_int t) in
  [
    Test.test_observed_list
      ~case_name:"switch continuous"
      ~given_list:[ obs 1; obs 3; obs 5 ]
      ~expected_list:[ 1; 7; 7 ]
      ~occ_encoding:Alcotest.int;
  ]

let test_memoized_diamond () =
  let refined_event = Bttfrp.Discrete.create () in
  let count = ref 0 in
  let mapped =
    Bttfrp.Discrete.map
      ~f:(fun x ->
        incr count;
        x + 1)
      refined_event
  in
  let observed = Bttfrp.Discrete.map2 ~f:( + ) mapped mapped in
  Bttfrp.refine refined_event (Bttfrp.Time.of_int 0) 10;
  let v1 = Bttfrp.observe ~produce:false observed (Bttfrp.Time.of_int 0) in
  let c1 = !count in
  let v2 = Bttfrp.observe ~produce:false observed (Bttfrp.Time.of_int 0) in
  [
    Test.test_observed_list
      ~case_name:"diamond values"
      ~given_list:[ v1; v2 ]
      ~expected_list:[ 22; 22 ]
      ~occ_encoding:Alcotest.int;
    Alcotest.test_case "memoized within one observe" `Quick (fun () ->
        Alcotest.(check int) "f called once for one observe" 1 c1);
  ]

let test_rederive_past_values () =
  let refined_event = Bttfrp.Continuous.create () in
  let observed = Bttfrp.Continuous.map ~f:(fun x -> x * 10) refined_event in
  Bttfrp.refine refined_event (Bttfrp.Time.of_int 0) 1;
  Bttfrp.refine refined_event (Bttfrp.Time.of_int 10) 2;
  let obs t = Bttfrp.observe ~produce:false observed (Bttfrp.Time.of_int t) in
  [
    Test.test_observed_list
      ~case_name:"past values re-derived"
      ~given_list:[ obs 10; obs 0; obs 10; obs 5 ]
      ~expected_list:[ 20; 10; 20; 10 ]
      ~occ_encoding:Alcotest.int;
  ]

let test_driver () =
  let event = Bttfrp.Continuous.create () in
  let mapped = Bttfrp.Continuous.map ~f:(fun x -> x * 2) event in
  Bttfrp.refine_all event [ (4, 4); (0, 0); (2, 2) ];
  let obs = Bttfrp.observe_all ~produce:false mapped [ 0; 2; 3; 4 ] in
  [
    Test.test_observed_list
      ~case_name:"refine_all / observe_all"
      ~given_list:obs
      ~expected_list:[ Some 0; Some 4; Some 4; Some 8 ]
      ~occ_encoding:Alcotest.(option int);
  ]

let test_fix_discrete () =
  let (counter, _) =
    Bttfrp.Discrete.fix ~fix_f:(fun event ->
        let prev = Bttfrp.Discrete.previous ~origin:0 event in
        (Bttfrp.Discrete.map ~f:(fun x -> x + 1) prev, ()))
  in
  let obs t =
    Bttfrp.observe_opt ~produce:false counter (Bttfrp.Time.of_int t)
  in
  [
    Test.test_observed_list
      ~case_name:"fix discrete counter"
      ~given_list:[ obs 0; obs 1; obs 2; obs 3; obs 4 ]
      ~expected_list:[ Some 1; Some 2; Some 3; Some 4; Some 5 ]
      ~occ_encoding:Alcotest.(option int);
  ]

let test_observable_window () =
  let event = Bttfrp.Continuous.create () in
  Bttfrp.set_observable_window 2 5;
  Bttfrp.refine_all event [ (0, 0); (2, 2); (4, 4); (6, 6) ];
  let obs t = Bttfrp.observe_opt ~produce:false event (Bttfrp.Time.of_int t) in
  let given = [ obs 1; obs 2; obs 3; obs 5; obs 6 ] in
  Bttfrp.set_observable_window 0 max_int;
  [
    Test.test_observed_list
      ~case_name:"observable window"
      ~given_list:given
      ~expected_list:[ None; Some 2; Some 2; Some 4; None ]
      ~occ_encoding:Alcotest.(option int);
  ]

let tests =
  [
    ("discrete primitive", test_primitive_discrete ());
    ("continuous primitive", test_primitive_continuous ());
    ("discrete map", test_map_discrete ());
    ("discrete map2", test_map2_discrete ());
    ("continuous map", test_map_continuous ());
    ("continuous map2", test_map2_continuous ());
    ("continuous complete", test_complete ());
    ("continuous fix", test_fix_continuous ());
    ("continuous constant", test_constant_continuous ());
    ("discrete merge", test_merge_discrete ());
    ("discrete filter", test_filter_discrete ());
    ("observe_opt", test_observe_opt ());
    ("continuous merge", test_merge_continuous ());
    ("continuous filter", test_filter_continuous ());
    ("discrete switch", test_switch_discrete ());
    ("continuous switch", test_switch_continuous ());
    ("diamond memoized", test_memoized_diamond ());
    ("past values re-derived", test_rederive_past_values ());
    ("driver refine_all/observe_all", test_driver ());
    ("discrete fix", test_fix_discrete ());
    ("observable window", test_observable_window ());
  ]

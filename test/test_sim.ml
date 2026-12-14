let queue_t = Alcotest.(option (list int))

let light_t = Alcotest.(option bool)

let test_sim () =
  let schedule = [ (0, 1); (1, 2); (3, 3) ] in
  let (queue_trace, light_trace) =
    Sim.run ~green_ticks:2 ~red_ticks:2 ~ticks:5 schedule
  in
  [
    Test.test_observed_list
      ~case_name:"queue trace"
      ~given_list:queue_trace
      ~expected_list:[ Some []; Some []; Some []; Some [ 3 ]; Some [] ]
      ~occ_encoding:queue_t;
    Test.test_observed_list
      ~case_name:"light trace"
      ~given_list:light_trace
      ~expected_list:[ Some true; Some true; Some false; Some false; Some true ]
      ~occ_encoding:light_t;
  ]

(* Time travel: observing past ticks after the run, out of order. *)
let test_time_travel () =
  let arrivals = Bttfrp.Discrete.create () in
  let (queue, _) = Sim.make ~green_ticks:2 ~red_ticks:2 arrivals in
  Bttfrp.refine_all arrivals [ (0, 1); (1, 2); (3, 3) ];
  let obs t = Bttfrp.observe_opt ~produce:false queue (Bttfrp.Time.of_int t) in
  [
    Test.test_observed_list
      ~case_name:"past ticks out of order"
      ~given_list:[ obs 4; obs 3; obs 0 ]
      ~expected_list:[ Some []; Some [ 3 ]; Some [] ]
      ~occ_encoding:queue_t;
  ]

let tests = test_sim () @ test_time_travel ()

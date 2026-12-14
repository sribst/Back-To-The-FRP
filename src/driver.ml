let ticker () =
  let ticks = Event.Discrete.create () in
  let n = ref 0 in
  let tick () =
    Event.refine ticks (Time.of_int !n) !n;
    incr n
  in
  (ticks, tick)

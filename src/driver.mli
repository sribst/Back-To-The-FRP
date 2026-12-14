(** Explicit tick driver: the caller advances logical time; the library never
    spawns threads and keeps no locks, so it stays deterministic and replayable.
*)

(** [ticker ()] returns [(ticks, tick)]: [ticks] is a discrete event that occurs
    with 0, 1, 2, ... each time [tick ()] is called. Drive [tick] from your own
    event loop, timer, or test script. *)
val ticker : unit -> (Event.discrete, int) Event.event * (unit -> unit)

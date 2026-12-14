(** A small deterministic simulator: a single-lane intersection with a traffic
    light and cars arriving at scheduled ticks.

    Everything is events over logical time — no threads, no wall clock — so a
    run is a pure function of the arrival schedule. *)

open Bttfrp

type phase = [ `Green | `Red ]

(* A discrete event occurring at every tick with the tick number. *)
let counter () : (discrete, int) event =
  fst
    (Discrete.fix ~fix_f:(fun e ->
         ( Discrete.map ~f:(fun x -> x + 1) (Discrete.previous ~origin:(-1) e),
           () )))

let phase_of ~green_ticks ~red_ticks t =
  let period = green_ticks + red_ticks in
  if t mod period < green_ticks then `Green else `Red

(** [make ~green_ticks ~red_ticks arrivals] builds the simulator events for the
    given arrival event (car id occurring at the tick it arrives). *)
let make ~green_ticks ~red_ticks (arrivals : (discrete, int) event) :
    (continuous, int list) event * (continuous, bool) event =
  let c = counter () in
  let light_steps = Discrete.map ~f:(phase_of ~green_ticks ~red_ticks) c in
  let arrivals_opt =
    Discrete.merge
      (Discrete.map ~f:(fun a -> Some a) arrivals)
      (Discrete.map ~f:(fun _ -> None) c)
  in
  let queue_steps =
    fst
      (Discrete.fix ~fix_f:(fun qs ->
           let pq = Discrete.previous ~origin:[] qs in
           let state =
             Discrete.map2 ~f:(fun pq ph -> (pq, ph)) pq light_steps
           in
           let qs' =
             Discrete.map2
               ~f:(fun (pq, ph) aopt ->
                 let arrived =
                   pq @ match aopt with Some a -> [ a ] | None -> []
                 in
                 match (ph, arrived) with
                 | (`Green, _ :: rest) -> rest
                 | _ -> arrived)
               state
               arrivals_opt
           in
           (qs', ())))
  in
  let queue = Continuous.complete queue_steps in
  let light =
    Continuous.map ~f:(fun ph -> ph = `Green) (Continuous.complete light_steps)
  in
  (queue, light)

(** [run ~green_ticks ~red_ticks ~ticks schedule] replays the arrival [schedule]
    ([(tick, car_id)]) over [ticks] ticks and returns the queue and light
    traces. Deterministic: same schedule, same traces. *)
let run ~green_ticks ~red_ticks ~ticks schedule =
  let arrivals = Discrete.create () in
  let (queue, light) = make ~green_ticks ~red_ticks arrivals in
  Bttfrp.refine_all arrivals schedule;
  let times = List.init ticks (fun t -> t) in
  ( Bttfrp.observe_all ~produce:false queue times,
    Bttfrp.observe_all ~produce:false light times )

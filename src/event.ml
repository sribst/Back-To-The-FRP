(** Implementation of the event model.

    Each event is a first-class module stored in a reference. It carries an
    occurrence {!Cache.t}, a validity {!Interval.t} and the list of derived
    events ({!production}) that are notified when it is refined or observed.

    Primitive events keep the full history of their occurrences. Derived events
    store only their latest value: on [observe] the value is re-derived from the
    derivation, memoized per query ({!observe_memo}) so each event is computed
    at most once per observation — bounded memory, no recomputation.

    Three signal kinds drive the lookup of a value: [`D] for an exact discrete
    occurrence, [`C] for the latest continuous value, and [`N] to fall back on
    the event's own kind. *)

type signal_type = [ `C | `D | `N ]

module type Event = sig
  type t

  val uid : int

  val primitive : bool

  val definition : signal_type -> Time.t -> (Time.t * t) option

  val cache : t Cache.t ref

  val interval_time : Interval.t ref

  val push : Time.t -> unit

  val refine : Time.t -> Time.t -> t -> unit

  val observe : produce:bool -> Time.t -> t

  val invalidate : Time.t -> unit
end

module type Sig = sig
  include Event

  val production : (module Event) list ref
end

type ('t, 'a) event = (module Sig with type t = 'a) ref

let next_uid = ref 0

let new_uid () =
  incr next_uid;
  !next_uid

(* Memo table for one top-level [observe] call: (event uid, time) -> result.
   Reset at each [observe], so derived events are computed at most once per
   query without keeping any persistent per-time cache. *)
let observe_memo : (int * int, Obj.t) Hashtbl.t = Hashtbl.create 64

let create (type t) signal_type =
  ref
    (module struct
      type nonrec t = t

      let uid = new_uid ()

      let cache = ref Cache.empty

      let interval_time = ref Interval.empty

      let production = ref []

      let primitive = true

      let rec search time = function
        | `D -> Cache.occurence time !cache
        | `C -> Cache.last_occurence time !cache
        | _ -> search time signal_type

      let definition search_signal_type time = search time search_signal_type

      let invalidate_production time =
        List.iter (fun (module E : Event) -> E.invalidate time) !production

      let refine time _time' occurence =
        cache := Cache.add !cache time occurence;
        invalidate_production time

      let push _ = ()

      let invalidate _ = ()

      let propagate time =
        List.iter (fun (module E : Event) -> E.push time) !production

      let observe ~produce time =
        match definition signal_type time with
        | None -> raise Not_found
        | Some (def_time, occurence) ->
            if produce then propagate def_time;
            occurence
    end : Sig
      with type t = t)

let make (type t t') ~signal_type ~event ~definition:new_definition
    ~push:new_push =
  let module Event = (val !event : Sig with type t = t) in
  let new_event =
    ref
      (module struct
        type nonrec t = t'

        let uid = new_uid ()

        let cache = ref Cache.empty

        let interval_time = ref Interval.empty

        let production = ref []

        let primitive = false

        let refine time1 time2 occ =
          cache := Cache.add Cache.empty time1 occ;
          interval_time := Interval.validate !interval_time time1 time2

        let definition _search_signal_type time =
          if Time.before_origin time then None
          else
            let key = (uid, Time.to_int time) in
            match Hashtbl.find_opt observe_memo key with
            | Some res -> (Obj.magic res : (Time.t * t') option)
            | None ->
                let res =
                  match new_definition time with
                  | None -> None
                  | Some (def_time, occ) as time_occ ->
                      refine def_time time occ;
                      time_occ
                in
                Hashtbl.replace observe_memo key (Obj.magic res);
                res

        let invalidate_production time =
          List.iter (fun (module E : Event) -> E.invalidate time) !production

        let invalidate time =
          if not (Interval.already_invalidate !interval_time time) then (
            interval_time := Interval.invalidate !interval_time time;
            invalidate_production time)

        let propagate time =
          let aux (module E : Event) = E.push time in
          List.iter aux !production

        let push time =
          match Event.definition `N time with
          | None -> invalidate time
          | Some (_def_time, occurence) -> (
              match new_push time occurence with
              | None -> invalidate time
              | Some (push_time, push_occ) ->
                  refine push_time push_time push_occ;
                  propagate push_time)

        let observe ~produce time =
          let (_time, is_valid) = Interval.valid time !interval_time in
          match definition signal_type time with
          | None -> raise Not_found
          | Some (def_time, occurence) ->
              if produce then propagate def_time
              else if not is_valid then invalidate_production time;
              occurence
      end : Sig
        with type t = t')
  in
  let module New_Event = (val !new_event : Sig with type t = t') in
  Event.production := (module New_Event) :: !Event.production;
  new_event

let make2 (type t1 t2 t') ~signal_type ~event1 ~event2 ~definition ~push =
  let module Event1 = (val !event1 : Sig with type t = t1) in
  let module Event2 = (val !event2 : Sig with type t = t2) in
  let new_event =
    ref
      (module struct
        type nonrec t = t'

        let uid = new_uid ()

        let cache = ref Cache.empty

        let interval_time = ref Interval.empty

        let production = ref []

        let primitive = false

        let refine time1 time2 occ =
          cache := Cache.add Cache.empty time1 occ;
          interval_time := Interval.validate !interval_time time1 time2

        let definition _search_signal_type time =
          if Time.before_origin time then None
          else
            let key = (uid, Time.to_int time) in
            match Hashtbl.find_opt observe_memo key with
            | Some res -> (Obj.magic res : (Time.t * t') option)
            | None ->
                let res =
                  match definition time with
                  | None -> None
                  | Some (found_time, occ) as time_occ ->
                      refine found_time time occ;
                      time_occ
                in
                Hashtbl.replace observe_memo key (Obj.magic res);
                res

        let invalidate_production time =
          let invalidate (module E : Event) = E.invalidate time in
          List.iter invalidate !production

        let invalidate t =
          if not (Interval.already_invalidate !interval_time t) then (
            interval_time := Interval.invalidate !interval_time t;
            invalidate_production t)

        let propagate time =
          let aux (module E : Event) = E.push time in
          List.iter aux !production

        let push t =
          match (Event1.definition `N t, Event2.definition `N t) with
          | (None, None) -> invalidate t
          | (o1, o2) -> (
              match push o1 o2 with
              | None -> invalidate t
              | Some (t, o) ->
                  refine t t o;
                  propagate t)

        let observe ~produce time =
          let (_, is_valid) = Interval.valid time !interval_time in
          match definition signal_type time with
          | None -> raise Not_found
          | Some (def_time, occurence) ->
              if produce then propagate def_time
              else if not is_valid then invalidate_production def_time;
              occurence
      end : Sig
        with type t = t')
  in
  let module New_Event = (val !new_event : Sig with type t = t') in
  Event1.production := (module New_Event) :: !Event1.production;
  Event2.production := (module New_Event) :: !Event2.production;
  new_event

let event_definition (type t) event =
  let module Event = (val !event : Sig with type t = t) in
  Event.definition

let map signal_type ~f event =
  let definition time =
    match event_definition event `C time with
    | None -> None
    | Some (def_time, occ) -> Some (def_time, f occ)
  in
  let push time occ = Some (time, f occ) in
  make ~signal_type ~event ~definition ~push

let map2 signal_type ~f event1 event2 =
  let definition time =
    match
      ( event_definition event1 signal_type time,
        event_definition event2 signal_type time )
    with
    | (None, _) | (_, None) -> None
    | (Some (found_time1, occ1), Some (found_time2, occ2)) ->
        Some (max found_time1 found_time2, f occ1 occ2)
  in
  let push occ1 occ2 =
    match (occ1, occ2) with
    | (None, _) | (_, None) -> None
    | (Some (time1, occ1), Some (time2, occ2)) ->
        Some (max time1 time2, f occ1 occ2)
  in
  make2 ~signal_type ~event1 ~event2 ~definition ~push

let merge signal_type event1 event2 =
  let definition time =
    match
      ( event_definition event1 signal_type time,
        event_definition event2 signal_type time )
    with
    | (Some (time1, occ1), Some (time2, occ2)) ->
        if Time.to_int time2 > Time.to_int time1 then Some (time2, occ2)
        else Some (time1, occ1)
    | ((Some _ as occ1), None) -> occ1
    | (None, occ2) -> occ2
  in
  let push occ1 occ2 =
    match (occ1, occ2) with
    | (Some (time1, occ1), Some (time2, occ2)) ->
        if Time.to_int time2 > Time.to_int time1 then Some (time2, occ2)
        else Some (time1, occ1)
    | ((Some _ as occ1), None) -> occ1
    | (None, occ2) -> occ2
  in
  make2 ~signal_type ~event1 ~event2 ~definition ~push

let filter signal_type ~f event =
  let definition time =
    match event_definition event signal_type time with
    | Some (_, occ) as occ' -> if f occ then occ' else None
    | None -> None
  in
  let push time occ = if f occ then Some (time, occ) else None in
  make ~signal_type ~event ~definition ~push

let complete signal_type event =
  let definition time = event_definition event `C time in
  let push time occ = Some (time, occ) in
  make ~signal_type ~event ~definition ~push

let complete_default signal_type ~default event =
  let definition time =
    match event_definition event `C time with
    | None -> Some (Time.origin, default)
    | Some (def_time, occ) ->
        if def_time = time then Some (def_time, occ)
        else Some (Time.next def_time, default)
  in
  let push time occ = Some (time, occ) in
  make ~signal_type ~event ~definition ~push

let previous signal_type ~origin event =
  let definition time =
    if Time.before_origin (Time.prev time) then Some (Time.origin, origin)
    else
      match event_definition event signal_type (Time.prev time) with
      | None -> Some (Time.origin, origin)
      | Some (_time, o) -> Some (time, o)
  in
  let push _time _occ = None in
  make ~signal_type ~event ~definition ~push

let fix (type t) signal_type ~fix_f =
  let event = create signal_type in
  let (event', value) = fix_f event in
  let module Event' = (val !event' : Sig with type t = t) in
  let module Event = (val !event : Sig with type t = t) in
  Event'.production := !Event.production;
  event := !event';
  (event, value)

type discrete

type continuous

let switch (type s a) signal_type (outer : (discrete, (s, a) event) event) :
    (s, a) event =
  let definition time =
    match event_definition outer `C time with
    | None -> None
    | Some (switch_time, inner) -> (
        match event_definition inner signal_type time with
        | Some (def_time, occ) -> Some (max switch_time def_time, occ)
        | None -> None)
  in
  let push _time _occ = None in
  make ~signal_type ~event:outer ~definition ~push

module Discrete = struct
  let create () = create `D

  let map ~f event = map `D ~f event

  let map2 ~f e1 e2 = map2 `D ~f e1 e2

  let merge e1 e2 = merge `D e1 e2

  let filter ~f event = filter `D ~f event

  let switch outer = switch `D outer

  let previous ~origin event = previous `D ~origin event

  let fix ~fix_f = fix `D ~fix_f
end

module Continuous = struct
  let create () = create `C

  let map ~f event = map `C ~f event

  let map2 ~f e1 e2 = map2 `C ~f e1 e2

  let complete event = complete `C event

  let complete_default ~default event = complete_default `C ~default event

  let previous ~origin event = previous `C ~origin event

  let fix ~fix_f = fix `C ~fix_f

  let constant value = complete_default ~default:value (Discrete.create ())

  let merge e1 e2 = merge `C e1 e2

  let filter ~f event = filter `C ~f event

  let switch outer = switch `C outer
end

exception Not_primitive

exception Before_origin

(* The observable window [window_lo, window_hi]: observe is only defined
   inside it, and primitive values refined outside it are pruned, so stored
   input is the minimum needed to answer queries in the window. *)
let window_lo = ref 0

let window_hi = ref max_int

let in_window time =
  let t = Time.to_int time in
  !window_lo <= t && t <= !window_hi

let set_observable_window lo hi =
  if lo < 0 || hi < lo then invalid_arg "set_observable_window"
  else (
    window_lo := lo;
    window_hi := hi)

let observable_window () = (!window_lo, !window_hi)

let refine (type t) event time occurence =
  if Time.before_origin time then raise Before_origin
  else if not (in_window time) then () (* outside the window: not stored *)
  else
    let module E = (val !event : Sig with type t = t) in
    if E.primitive then (
      (* prune stored values outside the window: minimum storage *)
      E.cache := Cache.filter (fun t _ -> in_window t) !E.cache;
      E.refine time time occurence)
    else raise Not_primitive

let observe (type t) ?(produce = true) event time =
  if Time.before_origin time then raise Before_origin
  else if not (in_window time) then raise Not_found
  else (
    Hashtbl.reset observe_memo;
    let module E = (val !event : Sig with type t = t) in
    E.observe ~produce time)

let observe_opt (type t) ?(produce = true) event time =
  if Time.before_origin time then raise Before_origin
  else if not (in_window time) then None
  else
    let module E = (val !event : Sig with type t = t) in
    try Some (E.observe ~produce time) with Not_found -> None

let refine_all (type t) event inputs =
  List.iter
    (fun (time, occ) -> refine event (Time.of_int time) occ)
    (List.stable_sort (fun (t1, _) (t2, _) -> compare t1 t2) inputs)

let observe_all (type t) ?(produce = true) event times =
  List.map (fun time -> observe_opt ~produce event (Time.of_int time)) times

let empty (type t) event =
  let module E = (val !event : Sig with type t = t) in
  let _ = E.cache := Cache.empty in
  E.interval_time := Interval.empty

(** {2 Debugging} *)

let print_value (type t) event fct =
  let module Sig = (val !event : Sig with type t = t) in
  Cache.print !Sig.cache fct

let print_time (type t) event =
  let module Sig = (val !event : Sig with type t = t) in
  Interval.print !Sig.interval_time

let get_interval_list (type t) event =
  let module Sig = (val !event : Sig with type t = t) in
  let to_list time is_valid acc = (Time.to_int time, is_valid) :: acc in
  Interval.fold to_list !Sig.interval_time []

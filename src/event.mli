(** Internal implementation of events.

    An event is a first-class module stored in a reference, holding an
    occurrence {!Cache.t}, a validity {!Interval.t} and the list of derived
    events that must be notified when it changes. Primitive events keep their
    full occurrence history; derived events store only their latest value and
    re-derive past values on demand (memoized per [observe] call). *)

(** Phantom type of discrete events. *)
type discrete

(** Phantom type of continuous events. *)
type continuous

(** Raised by {!refine} on a derived event. *)
exception Not_primitive

(** Raised by {!refine} and {!observe} before {!Time.origin}. *)
exception Before_origin

(** An event of kind ['t] carrying values of type ['a]. *)
type ('t, 'a) event

module Discrete : sig
  (** Fresh primitive discrete event. *)
  val create : unit -> (discrete, 'a) event

  (** [map ~f e] occurs with [f v] whenever [e] occurs with [v]. *)
  val map : f:('a -> 'b) -> (discrete, 'a) event -> (discrete, 'b) event

  (** [map2 ~f e1 e2] occurs with [f v1 v2] when both [e1] and [e2] occur. *)
  val map2 :
    f:('a -> 'b -> 'c) ->
    (discrete, 'a) event ->
    (discrete, 'b) event ->
    (discrete, 'c) event

  (** [merge e1 e2] occurs with the value of [e1] when [e1] occurs, otherwise
      with the value of [e2]. *)
  val merge :
    (discrete, 'a) event -> (discrete, 'a) event -> (discrete, 'a) event

  (** [filter ~f e] occurs with [v] only when [e] occurs with [v] and [f v] is
      [true]. *)
  val filter : f:('a -> bool) -> (discrete, 'a) event -> (discrete, 'a) event

  (** [switch outer] follows the current inner event of the event-of-events
      [outer]. *)
  val switch : (discrete, (discrete, 'a) event) event -> (discrete, 'a) event

  (** [previous ~origin e] occurs at [t] with the value of [e] at [t - 1]. *)
  val previous : origin:'a -> (discrete, 'a) event -> (discrete, 'a) event

  (** Recursive definition of a discrete event (must be time-guarded). *)
  val fix :
    fix_f:((discrete, 'a) event -> (discrete, 'a) event * 'b) ->
    (discrete, 'a) event * 'b
end

module Continuous : sig
  (** Fresh primitive continuous event. *)
  val create : unit -> (continuous, 'a) event

  (** [map ~f e] holds [f v] where [e] holds [v]. *)
  val map : f:('a -> 'b) -> (continuous, 'a) event -> (continuous, 'b) event

  (** [map2 ~f e1 e2] holds [f v1 v2] where [e1] holds [v1] and [e2] holds [v2].
  *)
  val map2 :
    f:('a -> 'b -> 'c) ->
    (continuous, 'a) event ->
    (continuous, 'b) event ->
    (continuous, 'c) event

  (** Lift a discrete event to a continuous one holding its last value. *)
  val complete : (discrete, 'a) event -> (continuous, 'a) event

  (** Like {!complete}, holding [default] before the first occurrence. *)
  val complete_default :
    default:'a -> (discrete, 'a) event -> (continuous, 'a) event

  (** Value of the input at the previous instant, [origin] at {!Time.origin}. *)
  val previous : origin:'a -> (continuous, 'a) event -> (continuous, 'a) event

  (** Recursive definition of a continuous event (must be time-guarded, e.g.
      through {!previous}; an unguarded self-reference diverges). *)
  val fix :
    fix_f:((continuous, 'a) event -> (continuous, 'a) event * 'b) ->
    (continuous, 'a) event * 'b

  (** [constant v] is the continuous event that holds [v] at every instant. *)
  val constant : 'a -> (continuous, 'a) event

  (** [merge e1 e2] holds the value of whichever input changed last. *)
  val merge :
    (continuous, 'a) event -> (continuous, 'a) event -> (continuous, 'a) event

  (** [filter ~f e] holds [v] where [e] holds [v] and [f v] is [true]. *)
  val filter :
    f:('a -> bool) -> (continuous, 'a) event -> (continuous, 'a) event

  (** [switch outer] follows the current inner event of the event-of-events
      [outer]. *)
  val switch :
    (discrete, (continuous, 'a) event) event -> (continuous, 'a) event
end

(** Set a primitive event to a value at an instant.

    @raise Before_origin if the instant is before {!Time.origin}.
    @raise Not_primitive if the event is derived. *)
val refine : ('t, 'a) event -> Time.t -> 'a -> unit

(** Value of the event at an instant.

    @raise Before_origin if the instant is before {!Time.origin}.
    @raise Not_found if the event has no value at that instant. *)
val observe : ?produce:bool -> ('t, 'a) event -> Time.t -> 'a

(** [observe_opt e t] is [Some v] if [e] has value [v] at [t], [None] otherwise.

    @raise Before_origin if the instant is before {!Time.origin}. *)
val observe_opt : ?produce:bool -> ('t, 'a) event -> Time.t -> 'a option

(** [refine_all e inputs] refines the primitive event [e] at each
    [(time, value)] of [inputs], applied in increasing time order (the list may
    be given out of order; on equal times the last one wins). Batch driver entry
    point.

    @raise Before_origin if a time is before {!Time.origin}.
    @raise Not_primitive if [e] is a derived event. *)
val refine_all : ('t, 'a) event -> (int * 'a) list -> unit

(** [observe_all e times] is [observe_opt e t] for each [t] of [times]. *)
val observe_all : ?produce:bool -> ('t, 'a) event -> int list -> 'a option list

(** Forget all cached occurrences and validity intervals of the event. *)
val empty : ('t, 'a) event -> unit

(** Print the cached occurrences of the event. Debugging helper. *)
val print_value : ('t, 'a) event -> ('a -> string) -> string -> unit

(** Print the validity intervals of the event. Debugging helper. *)
val print_time : ('t, 'a) event -> string -> unit

(** Validity bindings of the event, as [(time, is_valid)] pairs. Debugging
    helper. *)
val get_interval_list : ('t, 'a) event -> (int * bool) list

(** {2 Observable window} *)

(** [set_observable_window lo hi] restricts observation to [lo, hi]: [observe]
    is undefined (Not_found / None) outside it, and primitive values refined
    outside it are pruned from storage. *)
val set_observable_window : int -> int -> unit

(** [observable_window ()] is the current [lo, hi] window. *)
val observable_window : unit -> int * int

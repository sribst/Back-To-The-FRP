(** Functional reactive programming over a discrete logical time.

    An {{!event} event} is a value that evolves over {{!Time.t} logical time}. A
    {!discrete} event occurs at isolated instants, while a {!continuous} event
    holds a value over intervals of time.

    Primitive events are created with {!Discrete.create} or
    {!Continuous.create}, fed with {!refine} and read with {!observe}. Derived
    events are built from them with {!Discrete.map}, {!Continuous.map},
    {!Continuous.map2}, {!Continuous.complete}, {!Continuous.complete_default},
    {!Continuous.previous} and {!Continuous.fix}.

    Values are pulled on demand: primitive events keep the history of their
    occurrences, derived events keep only their latest value and re-derive past
    values when observed (memoized per {!observe} call), so memory stays bounded
    and each event is computed at most once per observation. *)

module Time : sig
  (** Logical time: a non-negative integer instant. The first valid instant is
      {!origin}. *)

  (** An instant on the logical timeline. *)
  type time

  (** Alias for {!time}. *)
  type t = time

  (** The first instant, {!val:origin} = 0. *)
  val origin : time

  (** [next t] is the instant immediately after [t]. *)
  val next : time -> time

  (** [prev t] is the instant immediately before [t]. *)
  val prev : time -> time

  (** Equality on instants. *)
  val ( = ) : time -> time -> bool

  (** [before_origin t] is [true] iff [t] lies before {!origin}, i.e. is not a
      valid instant. *)
  val before_origin : time -> bool

  (** [of_string s] parses an integer into an instant. *)
  val of_string : string -> time

  (** [to_string t] renders an instant as a decimal integer. *)
  val to_string : time -> string

  (** [of_int i] is the instant [i]. *)
  val of_int : int -> time

  (** [to_int t] is the integer representation of [t]. *)
  val to_int : time -> int
end

(** A reactive value of type ['a] indexed by {{!Time.t} time}. The phantom type
    ['t] is either {!discrete} or {!continuous} and describes how the event
    evolves: a discrete event occurs at isolated instants, a continuous event
    holds its value over intervals of time. *)
type ('t, 'a) event

(** Phantom type of events that occur at isolated instants. *)
type discrete

(** Phantom type of events that hold a value over intervals of time. *)
type continuous

(** Raised by {!refine} when applied to a derived event. *)
exception Not_primitive

(** Raised by {!refine} and {!observe} when the instant is before
    {!Time.origin}. *)
exception Before_origin

module Discrete : sig
  (** [create ()] is a fresh primitive discrete event with no occurrence yet. *)
  val create : unit -> (discrete, 'a) event

  (** [map ~f e] is the discrete event that occurs with [f v] whenever [e]
      occurs with [v]. *)
  val map : f:('a -> 'b) -> (discrete, 'a) event -> (discrete, 'b) event

  (** [map2 ~f e1 e2] is the discrete event that occurs with [f v1 v2] when both
      [e1] occurs with [v1] and [e2] occurs with [v2]. *)
  val map2 :
    f:('a -> 'b -> 'c) ->
    (discrete, 'a) event ->
    (discrete, 'b) event ->
    (discrete, 'c) event

  (** [merge e1 e2] is the discrete event that occurs with the value of [e1]
      when [e1] occurs, otherwise with the value of [e2]. *)
  val merge :
    (discrete, 'a) event -> (discrete, 'a) event -> (discrete, 'a) event

  (** [filter ~f e] is the discrete event that occurs with [v] only when [e]
      occurs with [v] and [f v] is [true]. *)
  val filter : f:('a -> bool) -> (discrete, 'a) event -> (discrete, 'a) event

  (** [switch outer] follows the inner event carried by the latest occurrence of
      the event-of-events [outer]: it occurs whenever the current inner event
      occurs. *)
  val switch : (discrete, (discrete, 'a) event) event -> (discrete, 'a) event

  (** [previous ~origin e] is the discrete event whose occurrence at time [t] is
      the occurrence of [e] at [t - 1], and [origin] at {!Time.origin}. *)
  val previous : origin:'a -> (discrete, 'a) event -> (discrete, 'a) event

  (** [fix ~fix_f] defines a discrete event recursively, like {!Continuous.fix}.
      The recursion must be time-guarded (e.g. through {!previous}); an
      unguarded self-reference diverges. *)
  val fix :
    fix_f:((discrete, 'a) event -> (discrete, 'a) event * 'b) ->
    (discrete, 'a) event * 'b
end

module Continuous : sig
  (** [create ()] is a fresh primitive continuous event with no valid interval
      yet. *)
  val create : unit -> (continuous, 'a) event

  (** [map ~f e] is the continuous event holding [f v] exactly where [e] holds
      [v]. *)
  val map : f:('a -> 'b) -> (continuous, 'a) event -> (continuous, 'b) event

  (** [map2 ~f e1 e2] is the continuous event holding [f v1 v2] where [e1] holds
      [v1] and [e2] holds [v2]. *)
  val map2 :
    f:('a -> 'b -> 'c) ->
    (continuous, 'a) event ->
    (continuous, 'b) event ->
    (continuous, 'c) event

  (** [complete e] lifts the discrete event [e] to a continuous one that holds
      the last emitted value after each occurrence. *)
  val complete : (discrete, 'a) event -> (continuous, 'a) event

  (** [complete_default ~default e] is like {!complete}, but holds [default]
      from {!Time.origin} until the first occurrence of [e]. *)
  val complete_default :
    default:'a -> (discrete, 'a) event -> (continuous, 'a) event

  (** [previous ~origin e] is the continuous event whose value at time [t] is
      the value of [e] at [t - 1], and [origin] at {!Time.origin}. *)
  val previous : origin:'a -> (continuous, 'a) event -> (continuous, 'a) event

  (** [fix ~fix_f] defines a continuous event recursively: [fix_f] receives the
      event being defined and returns the event it is equal to, together with an
      auxiliary value. Useful for feedback loops, e.g. a text that depends on
      its own previous value. The recursion must be time-guarded (e.g. through
      {!previous}); an unguarded self-reference diverges. *)
  val fix :
    fix_f:((continuous, 'a) event -> (continuous, 'a) event * 'b) ->
    (continuous, 'a) event * 'b

  (** [constant v] is the continuous event that holds [v] at every instant, from
      {!Time.origin} onward. *)
  val constant : 'a -> (continuous, 'a) event

  (** [merge e1 e2] is the continuous event holding the value of whichever input
      changed last. *)
  val merge :
    (continuous, 'a) event -> (continuous, 'a) event -> (continuous, 'a) event

  (** [filter ~f e] is the continuous event holding [v] exactly where [e] holds
      [v] and [f v] is [true]; it has no value where [f] fails. *)
  val filter :
    f:('a -> bool) -> (continuous, 'a) event -> (continuous, 'a) event

  (** [switch outer] follows the inner event carried by the latest value of the
      event-of-events [outer]: it holds the current inner event's value. *)
  val switch :
    (discrete, (continuous, 'a) event) event -> (continuous, 'a) event
end

(** [refine e t v] sets the primitive event [e] to [v] at instant [t] and
    propagates the change to derived events.

    @raise Before_origin if [t] is before {!Time.origin}.
    @raise Not_primitive if [e] is a derived event. *)
val refine : ('t, 'a) event -> Time.t -> 'a -> unit

(** [observe e t] is the value of [e] at instant [t].

    With [~produce:true] (the default) the value is recomputed and propagated to
    dependent events; with [~produce:false] only the cached value is read.

    @raise Before_origin if [t] is before {!Time.origin}.
    @raise Not_found if [e] has no value at [t]. *)
val observe : ?produce:bool -> ('t, 'a) event -> Time.t -> 'a

(** [observe_opt e t] is [Some v] if [e] has value [v] at instant [t], and
    [None] if it has none.

    @raise Before_origin if [t] is before {!Time.origin}. *)
val observe_opt : ?produce:bool -> ('t, 'a) event -> Time.t -> 'a option

(** [refine_all e inputs] refines the primitive event [e] at each
    [(time, value)] of [inputs], applied in increasing time order (the list may
    be given out of order; on equal times the last one wins). Batch driver entry
    point: feed a whole scenario into an event at once.

    @raise Before_origin if a time is before {!Time.origin}.
    @raise Not_primitive if [e] is a derived event. *)
val refine_all : ('t, 'a) event -> (int * 'a) list -> unit

(** [observe_all e times] is [observe_opt e t] for each [t] of [times]. *)
val observe_all : ?produce:bool -> ('t, 'a) event -> int list -> 'a option list

(** [empty e] forgets all cached occurrences and validity intervals of [e]. *)
val empty : ('t, 'a) event -> unit

(** [print_value e pp name] prints the cached occurrences of [e] using [pp] to
    render values. Debugging helper. *)
val print_value : ('t, 'a) event -> ('a -> string) -> string -> unit

(** [print_time e name] prints the validity intervals of [e]. Debugging helper.
*)
val print_time : ('t, 'a) event -> string -> unit

(** [get_interval_list e] is the list of [(time, is_valid)] bindings of the
    validity interval map of [e]. Debugging helper. *)
val get_interval_list : ('t, 'a) event -> (int * bool) list

(** {2 Observable window and denotational semantics}

    Denotationally, an event [e] denotes a partial function from
    {{!Time.t} time} to values: [observe e t] is [e]'s value at [t], and is
    undefined ([Not_found] / [None]) when [t] has no value or lies outside the
    observable window. Derived events denote composed functions, e.g.
    [[map ~f e]] = [f] composed with [[e]].

    [set_observable_window lo hi] restricts this domain to [[lo, hi]]: queries
    outside the window are undefined, and primitive values refined outside it
    are pruned, so the stored input is the minimum needed to answer queries
    inside the window. *)

(** [set_observable_window lo hi] restricts observation to [[lo, hi]].

    @raise Invalid_argument if [lo < 0] or [hi < lo]. *)
val set_observable_window : int -> int -> unit

(** [observable_window ()] is the current window [[lo, hi]] (default
    [[0, max_int]]). *)
val observable_window : unit -> int * int

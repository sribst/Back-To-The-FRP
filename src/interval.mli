(** Validity intervals of a continuous event: a map from instants to booleans
    recording from which instant the event has a defined (valid) value. *)

(** Validity intervals: [true] at instant [t] means the event is valid from [t]
    until the next binding. *)
type t

(** No validity recorded. *)
val empty : t

(** [valid t i] is the binding in effect at [t]: [Some] time and validity flag
    of the latest binding at or before [t], or [(-1, false)] if there is none.
*)
val valid : Time.t -> t -> Time.t * bool

(** [clean i] drops redundant bindings, keeping only the ones where the validity
    flag changes. *)
val clean : t -> t

(** [invalidate i t] marks the event as invalid from [t] onward. *)
val invalidate : t -> Time.t -> t

(** [already_invalidate i t] is [true] iff [i] already records an invalidation
    at or before [t]. *)
val already_invalidate : t -> Time.t -> bool

(** [validate i t1 t2] marks the event as valid over the interval [[t1, t2]]. *)
val validate : t -> Time.t -> Time.t -> t

(** [print i name] prints the validity bindings. Debugging helper. *)
val print : t -> string -> unit

(** [fold f i acc] folds over the validity bindings in increasing time order. *)
val fold : (Time.time -> bool -> 'b -> 'b) -> t -> 'b -> 'b

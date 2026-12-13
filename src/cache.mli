(** Occurrence cache of an event: a map from instants to the value the event
    held at that instant. *)

(** Cached occurrences of an event of type ['a]. *)
type 'a t

(** The empty cache. *)
val empty : 'a t

(** [add c t v] records that the event held [v] at instant [t]. *)
val add : 'a t -> Time.t -> 'a -> 'a t

(** [occurence t c] is [Some (t, v)] iff the event occurred with [v] exactly at
    [t]. *)
val occurence : Time.t -> 'a t -> (Time.t * 'a) option

(** [last_occurence t c] is the most recent occurrence at or before [t], as
    [Some (t', v)] with [t' <= t]. *)
val last_occurence : Time.t -> 'a t -> (Time.t * 'a) option

(** [filter p c] keeps only the bindings satisfying [p]. *)
val filter : (Time.time -> 'a -> bool) -> 'a t -> 'a t

(** [print c pp name] prints the cached occurrences using [pp] to render values.
    Debugging helper. *)
val print : 'a t -> ('a -> string) -> string -> unit

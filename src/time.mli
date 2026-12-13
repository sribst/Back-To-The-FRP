(** Logical time used to index events: a non-negative integer instant. *)

(** An instant on the logical timeline. *)
type time

(** Alias for {!time}. *)
type t = time

(** The first instant, equal to [0]. *)
val origin : time

(** [next t] is the instant immediately after [t]. *)
val next : time -> time

(** [prev t] is the instant immediately before [t]. *)
val prev : time -> time

(** Equality on instants. *)
val ( = ) : time -> time -> bool

(** [before_origin t] is [true] iff [t] lies before {!origin}. *)
val before_origin : time -> bool

(** [of_string s] parses a decimal integer into an instant. *)
val of_string : string -> time

(** [to_string t] renders an instant as a decimal integer. *)
val to_string : time -> string

(** [of_int i] is the instant [i]. *)
val of_int : int -> time

(** [to_int t] is the integer representation of [t]. *)
val to_int : time -> int

module Timemap : sig
  (** Maps from instants to values, ordered by time. *)
  include Map.S with type key = time
end

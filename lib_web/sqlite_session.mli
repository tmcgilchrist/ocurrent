(** An SQLite-backed session store. *)

type t
type key = string
type value = string
type period = int64

val default_period : t -> period
val generate : ?expiry:period -> ?value:value -> t -> key
val clear : t -> key -> unit
val get : t -> key -> (value * period, Session_error.error) result
val set : ?expiry:period -> t -> key -> value -> unit
val create : Current.Db.t -> t

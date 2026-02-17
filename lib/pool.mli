type 'a t

type priority = [ `High | `Low ]

val create : label:string -> int -> unit t

val of_fn :
  label : string ->
  (priority:priority -> switch:Switch.t -> (unit -> 'a) * (unit -> unit)) ->
  'a t

val get :
  'a t ->
  priority:priority ->
  switch:Switch.t ->
  (unit -> 'a) * (unit -> unit)
(** [get ~priority ~switch t] returns a pair of [(acquire, cancel)] where
    [acquire ()] blocks until a resource is ready, and [cancel ()] aborts the
    request if still pending.
    The resource will be returned to the pool when [switch] is turned off. *)

val pp : _ t Fmt.t

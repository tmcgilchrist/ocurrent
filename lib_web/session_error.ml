(** Session error types.
    Inlined from the ocaml-session library which is incompatible with
    mirage-crypto >= 1.0. *)

type error =
  | Not_found  (** The key was not found. *)
  | Not_set    (** The key was found but had no associated value. *)

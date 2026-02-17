type command = string * string array

val pp_cmd : Format.formatter -> command -> unit

val exec :
  ?cwd:Fpath.t -> ?stdin:string ->
  ?pp_cmd:(Format.formatter -> command -> unit) ->
  ?pp_error_command:(Format.formatter -> unit) ->
  ?env:string array ->
  cancellable:bool -> job:Job.t -> command ->
  unit Current_term.S.or_error

val check_output :
  ?cwd:Fpath.t -> ?stdin:string ->
  ?pp_cmd:(Format.formatter -> command -> unit) ->
  ?pp_error_command:(Format.formatter -> unit) ->
  ?env:string array ->
  cancellable:bool -> job:Job.t -> command ->
  string Current_term.S.or_error

val with_tmpdir : ?prefix:string -> (Fpath.t -> 'a) -> 'a

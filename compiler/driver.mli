type options = Check_session.options

val default_options : options
val check : Source_file.t -> options:options -> (unit, Diagnostic.t list) result

val contract :
  Source_file.t -> options:options -> (string, Diagnostic.t list) result

val build :
  Source_file.t -> options:options -> (string, Diagnostic.t list) result

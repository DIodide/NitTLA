type action =
  | Commit of string
  | Branch of string
  | Switch of string
  | Merge of string

val command : action -> string

val run : string -> action list option

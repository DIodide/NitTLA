
open Core
type hash = string
[@@deriving sexp]

type t = {
  tree : hash;
  parents : hash list;
  message : string
}
[@@deriving sexp]

let seralize (t : t) : string = 
  sexp_of_t t |> Sexp.to_string
  
let deseralize (contents : string) : t =
  Sexp.of_string contents |> t_of_sexp
  

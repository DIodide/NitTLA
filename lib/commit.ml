
module Nit_hash = Hash
open Core
module Hash = Nit_hash (* Core also defines Hash; use ours *)

type t = {
  tree : Hash.t;
  parents : Hash.t list;
  message : string
}
[@@deriving sexp]

let seralize (t : t) : string = 
  sexp_of_t t |> Sexp.to_string
  
let deseralize (contents : string) : t =
  Sexp.of_string contents |> t_of_sexp
  

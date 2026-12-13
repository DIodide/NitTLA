module Nit_hash = Hash
open Core
module Hash = Nit_hash (* Core also defines Hash; use ours *)

type t = { tree : Hash.t; parents : Hash.t list; message : string }
[@@deriving sexp, equal]

let create ~(tree : Hash.t) ~(parents : Hash.t list) ~(message : string) : t =
  { tree; parents; message }

let tree (t : t) : Hash.t = t.tree
let parents (t : t) : Hash.t list = t.parents
let message (t : t) : string = t.message
let serialize (t : t) : string = sexp_of_t t |> Sexp.to_string
let deserialize (contents : string) : t = Sexp.of_string contents |> t_of_sexp

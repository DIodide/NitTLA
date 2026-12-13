module Nithash = Hash
open Core
module Hash = Nithash

type mode = File | Executable | Directory [@@deriving sexp, equal]

type node = { mode : mode; name : string; hash : Hash.t }
[@@deriving sexp, equal]

type t = { children : node list } [@@deriving sexp, equal]

let create (children : node list) : t = { children }
let children (t : t) : node list = t.children
let serialize (tree : t) : string = sexp_of_t tree |> Sexp.to_string
let deserialize (contents : string) : t = Sexp.of_string contents |> t_of_sexp

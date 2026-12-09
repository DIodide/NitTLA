open Core

type t = {
  children: (int * string * string) list
}
[@@deriving sexp]

let seralize (tree: t) : string = (sexp_of_t tree) |> Sexp.to_string
let deseralize (contents : string) : t =
  Sexp.of_string contents |> t_of_sexp

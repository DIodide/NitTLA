module Nithash = Hash
open Core
module Hash = Nithash

type mode = File | Executable | Directory [@@deriving sexp, equal]

type node = { mode : mode; name : string; hash : Hash.t }
[@@deriving sexp, equal]

type t = { children : node list } [@@deriving sexp, equal]

let seralize (tree : t) : string = sexp_of_t tree |> Sexp.to_string
let deseralize (contents : string) : t = Sexp.of_string contents |> t_of_sexp

let%test "round_trip empty" =
  equal (deseralize (seralize { children = [] })) { children = [] }

let%test "round_trip non empty" =
  let tree =
    { children = [ { mode = File; name = "name"; hash = Hash.of_string "1" } ] }
  in
  equal (deseralize (seralize tree)) tree

let%test "round trip mode not equal" =
  let tree1 =
    { children = [ { mode = File; name = "name"; hash = Hash.of_string "1" } ] }
  in
  let tree2 =
    {
      children =
        [ { mode = Executable; name = "name"; hash = Hash.of_string "1" } ];
    }
  in
  not (equal (deseralize (seralize tree1)) tree2)

let%test "round trip name not equal" =
  let tree1 =
    { children = [ { mode = File; name = "name"; hash = Hash.of_string "1" } ] }
  in
  let tree2 =
    {
      children = [ { mode = File; name = "name1"; hash = Hash.of_string "1" } ];
    }
  in
  not (equal (deseralize (seralize tree1)) tree2)

let%test "round trip hash not equal" =
  let tree1 =
    { children = [ { mode = File; name = "name"; hash = Hash.of_string "1" } ] }
  in
  let tree2 =
    {
      children = [ { mode = File; name = "name"; hash = Hash.of_string "12" } ];
    }
  in
  not (equal (deseralize (seralize tree1)) tree2)

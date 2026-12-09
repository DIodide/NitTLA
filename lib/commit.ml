module Nit_hash = Hash
open Core
module Hash = Nit_hash (* Core also defines Hash; use ours *)

type t = { tree : Hash.t; parents : Hash.t list; message : string }
[@@deriving sexp, equal]

let seralize (t : t) : string = sexp_of_t t |> Sexp.to_string
let deseralize (contents : string) : t = Sexp.of_string contents |> t_of_sexp

let%test "round_trip root commit" =
  let commit =
    { tree = Hash.of_string "abc"; parents = []; message = "initial" }
  in
  equal (deseralize (seralize commit)) commit

let%test "round_trip multiple parents" =
  let commit =
    {
      tree = Hash.of_string "abc";
      parents = [ Hash.of_string "p1"; Hash.of_string "p2" ];
      message = "merge";
    }
  in
  equal (deseralize (seralize commit)) commit

let%test "round_trip message with special characters" =
  let commit =
    {
      tree = Hash.of_string "abc";
      parents = [];
      message = "line one\nline \"two\" (with parens) \000 end";
    }
  in
  equal (deseralize (seralize commit)) commit

let%test "round trip tree not equal" =
  let c1 = { tree = Hash.of_string "abc"; parents = []; message = "m" } in
  let c2 = { tree = Hash.of_string "abd"; parents = []; message = "m" } in
  not (equal (deseralize (seralize c1)) c2)

let%test "round trip parents not equal" =
  let c1 =
    {
      tree = Hash.of_string "abc";
      parents = [ Hash.of_string "p1" ];
      message = "m";
    }
  in
  let c2 = { tree = Hash.of_string "abc"; parents = []; message = "m" } in
  not (equal (deseralize (seralize c1)) c2)

let%test "round trip message not equal" =
  let c1 = { tree = Hash.of_string "abc"; parents = []; message = "m" } in
  let c2 = { tree = Hash.of_string "abc"; parents = []; message = "n" } in
  not (equal (deseralize (seralize c1)) c2)

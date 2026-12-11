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

(* ---------- behaviour beyond round trips ---------- *)

let raises f = match f () with _ -> false | exception _ -> true

let sample =
  {
    tree = Hash.of_string "t1";
    parents = [ Hash.of_string "p1"; Hash.of_string "p2" ];
    message = "msg";
  }

(* Pins the on-disk format: if this changes, every existing commit hash
   changes too. *)
let%expect_test "serialized format" =
  print_endline (seralize sample);
  [%expect {| ((tree t1)(parents(p1 p2))(message msg)) |}]

let%test "seralize is deterministic" =
  String.equal (seralize sample) (seralize sample)

let%test "parent order matters" =
  not
    (equal sample
       { sample with parents = [ Hash.of_string "p2"; Hash.of_string "p1" ] })

let%test "round_trip empty message" =
  let c = { sample with message = "" } in
  equal (deseralize (seralize c)) c

let%test "round_trip unicode message" =
  let c = { sample with message = "fix: naïve café ✓" } in
  equal (deseralize (seralize c)) c

let%test "round_trip many parents" =
  let parents = List.init 50 ~f:(fun i -> Hash.of_string (Int.to_string i)) in
  let c = { sample with parents } in
  equal (deseralize (seralize c)) c

let%test "equal is reflexive" = equal sample sample

let%test "deseralize accepts fields in any order" =
  equal
    (deseralize "((message msg)(parents(p1 p2))(tree t1))")
    sample

let%test "deseralize empty string fails" = raises (fun () -> deseralize "")
let%test "deseralize truncated sexp fails" =
  raises (fun () -> deseralize "((tree t1)(parents")

let%test "deseralize missing field fails" =
  raises (fun () -> deseralize "((tree t1)(parents()))")

let%test "deseralize extra field fails" =
  raises (fun () ->
      deseralize "((tree t1)(parents())(message m)(author me))")

let%test "deseralize trailing garbage fails" =
  raises (fun () -> deseralize (seralize sample ^ " extra"))

let%test "deseralize parents not a list fails" =
  raises (fun () -> deseralize "((tree t1)(parents p1)(message m))")

let%test "identical commits hash the same" =
  Hash.equal
    (Hash.of_contents (seralize sample))
    (Hash.of_contents (seralize { sample with message = "msg" }))

let%test "changing the message changes the hash" =
  not
    (Hash.equal
       (Hash.of_contents (seralize sample))
       (Hash.of_contents (seralize { sample with message = "msg2" })))

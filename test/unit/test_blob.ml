open Core
open Test_helpers

let%test "round_trip empty" =
  let b = Blob.create "" in
  Blob.equal (Blob.deserialize (Blob.serialize b)) b

let%test "round_trip text" =
  let b = Blob.create "hello, world\n" in
  Blob.equal (Blob.deserialize (Blob.serialize b)) b

let%test "round_trip binary bytes" =
  let b = Blob.create "\000\001\255\n\r\000" in
  Blob.equal (Blob.deserialize (Blob.serialize b)) b

let%test "round trip contents not equal" =
  not (Blob.equal (Blob.deserialize (Blob.serialize (Blob.create "a"))) (Blob.create "b"))

(* ---------- behaviour beyond round trips ---------- *)

let all_bytes = String.init 256 ~f:Char.of_int_exn

let%test "serialize is the identity on contents" =
  List.for_all [ ""; "a"; "hello\n"; all_bytes ] ~f:(fun s ->
      String.equal (Blob.serialize (Blob.create s)) s)

let%test "deserialize accepts every byte value" =
  Blob.equal (Blob.deserialize all_bytes) (Blob.create all_bytes)

let%test "round_trip large blob" =
  let blob = Blob.create (String.make 1_000_000 'x') in
  Blob.equal (Blob.deserialize (Blob.serialize blob)) blob

let%test "serialize is deterministic" =
  let b = Blob.create "same input" in
  String.equal (Blob.serialize b) (Blob.serialize b)

let%test "equal is reflexive" = Blob.equal (Blob.create "abc") (Blob.create "abc")

let%test "equal is symmetric" =
  Bool.equal
    (Blob.equal (Blob.create "a") (Blob.create "b"))
    (Blob.equal (Blob.create "b") (Blob.create "a"))

let%test "equal is case sensitive" =
  not (Blob.equal (Blob.create "abc") (Blob.create "ABC"))

let%test "trailing newline matters" =
  not (Blob.equal (Blob.create "abc") (Blob.create "abc\n"))

let%test "empty is not a nul byte" =
  not (Blob.equal (Blob.create "") (Blob.create "\000"))

let%test "identical contents hash the same" =
  Hash.equal
    (Hash.of_contents (Blob.serialize (Blob.create "data")))
    (Hash.of_contents (Blob.serialize (Blob.create "data")))

let%test "different contents hash differently" =
  not
    (Hash.equal
       (Hash.of_contents (Blob.serialize (Blob.create "data")))
       (Hash.of_contents (Blob.serialize (Blob.create "data!"))))

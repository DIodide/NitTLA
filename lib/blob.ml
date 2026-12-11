type t = string

let create (contents : string) : t = contents
let contents (blob : t) : string = blob

let serialize (blob : t) : string = blob
let deserialize (contents : string) : t = contents
let equal = String.equal
let%test "round_trip empty" = String.equal (deserialize (serialize "")) ""

let%test "round_trip text" =
  let blob = "hello, world\n" in
  String.equal (deserialize (serialize blob)) blob

let%test "round_trip binary bytes" =
  let blob = "\000\001\255\n\r\000" in
  String.equal (deserialize (serialize blob)) blob

let%test "round trip contents not equal" =
  not (String.equal (deserialize (serialize "a")) "b")

(* ---------- behaviour beyond round trips ---------- *)

let all_bytes = String.init 256 Char.chr

let%test "serialize is the identity on contents" =
  List.for_all
    (fun s -> String.equal (serialize s) s)
    [ ""; "a"; "hello\n"; all_bytes ]

let%test "deserialize accepts every byte value" =
  String.equal (deserialize all_bytes) all_bytes

let%test "round_trip large blob" =
  let blob = String.make 1_000_000 'x' in
  equal (deserialize (serialize blob)) blob

let%test "serialize is deterministic" =
  String.equal (serialize "same input") (serialize "same input")

let%test "equal is reflexive" = equal "abc" "abc"
let%test "equal is symmetric" = equal "a" "b" = equal "b" "a"
let%test "equal is case sensitive" = not (equal "abc" "ABC")
let%test "trailing newline matters" = not (equal "abc" "abc\n")
let%test "empty is not a nul byte" = not (equal "" "\000")

let%test "identical contents hash the same" =
  Hash.equal
    (Hash.of_contents (serialize "data"))
    (Hash.of_contents (serialize "data"))

let%test "different contents hash differently" =
  not
    (Hash.equal
       (Hash.of_contents (serialize "data"))
       (Hash.of_contents (serialize "data!")))

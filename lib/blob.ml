type t = string

let create (contents : string) : t = contents
let contents (blob : t) : string = blob

let seralize (blob : t) : string = blob
let deseralize (contents : string) : t = contents
let equal = String.equal
let%test "round_trip empty" = String.equal (deseralize (seralize "")) ""

let%test "round_trip text" =
  let blob = "hello, world\n" in
  String.equal (deseralize (seralize blob)) blob

let%test "round_trip binary bytes" =
  let blob = "\000\001\255\n\r\000" in
  String.equal (deseralize (seralize blob)) blob

let%test "round trip contents not equal" =
  not (String.equal (deseralize (seralize "a")) "b")

(* ---------- behaviour beyond round trips ---------- *)

let all_bytes = String.init 256 Char.chr

let%test "seralize is the identity on contents" =
  List.for_all
    (fun s -> String.equal (seralize s) s)
    [ ""; "a"; "hello\n"; all_bytes ]

let%test "deseralize accepts every byte value" =
  String.equal (deseralize all_bytes) all_bytes

let%test "round_trip large blob" =
  let blob = String.make 1_000_000 'x' in
  equal (deseralize (seralize blob)) blob

let%test "seralize is deterministic" =
  String.equal (seralize "same input") (seralize "same input")

let%test "equal is reflexive" = equal "abc" "abc"
let%test "equal is symmetric" = equal "a" "b" = equal "b" "a"
let%test "equal is case sensitive" = not (equal "abc" "ABC")
let%test "trailing newline matters" = not (equal "abc" "abc\n")
let%test "empty is not a nul byte" = not (equal "" "\000")

let%test "identical contents hash the same" =
  Hash.equal
    (Hash.of_contents (seralize "data"))
    (Hash.of_contents (seralize "data"))

let%test "different contents hash differently" =
  not
    (Hash.equal
       (Hash.of_contents (seralize "data"))
       (Hash.of_contents (seralize "data!")))

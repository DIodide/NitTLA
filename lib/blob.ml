type t = string

let seralize (blob : t) : string = blob
let deseralize (contents : string) : t = contents
let equal = String.equal

let%test "round_trip empty" =
  String.equal (deseralize (seralize "")) ""

let%test "round_trip text" =
  let blob = "hello, world\n" in
  String.equal (deseralize (seralize blob)) blob

let%test "round_trip binary bytes" =
  let blob = "\000\001\255\n\r\000" in
  String.equal (deseralize (seralize blob)) blob

let%test "round trip contents not equal" =
  not (String.equal (deseralize (seralize "a")) "b")

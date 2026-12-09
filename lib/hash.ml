open Core

type t = string [@@deriving sexp]

let of_string (s : string) : t = s
let to_string (h : t) : string = h

let of_contents (s : string) : t =
  Digestif.SHA1.(digest_string s |> to_hex)

let equal = String.equal

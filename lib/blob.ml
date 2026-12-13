type t = string

let create (contents : string) : t = contents
let contents (blob : t) : string = blob
let serialize (blob : t) : string = blob
let deserialize (contents : string) : t = contents
let equal = String.equal

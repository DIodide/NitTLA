type t = {
  root : string;
  store : Store.t;
  refs : Refs.t;
}

let init (_ : string) : t = failwith "TODO"
   

let commit (_ : t) (_ : string) : unit = failwith "TODO"
let switch (_ : t) (_ : string) : unit = failwith "TODO"
let branch (_ : t) (_ : string) : unit = failwith "TODO"

type t = {
  objects_dir : string;
}

let create (_ : string) : t = failwith "TODO"
let write (_ : t) (_ : Objects.t) : string = failwith "TODO"
let read (_ : t) (_ : string) : Objects.t = failwith "TODO"
let exists (_ : t) (_ : string) : bool = failwith "TODO"

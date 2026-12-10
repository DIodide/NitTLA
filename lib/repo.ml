type t = { root : string; store : Store.t; refs : Refs.t }

let init (root : string) : t =   
  let nit_base_dir = Filename.concat root ".git" in
  {
    root = root; 
    store = Store.create (Filename.concat nit_base_dir "objects");
    refs = Refs.create nit_base_dir;
  }

let commit (_ : t) (_ : string) : unit = failwith "TODO"

let switch (t : t) (branch : string) : unit =
  let branch_exists = Refs.branch_exists t.refs branch in
  if branch_exists then (
    Refs.set_head t.refs branch
  ) else (
    ()
  )

let branch (t : t) (branch: string) : unit =
  let branch_exists = Refs.branch_exists t.refs branch in
  if branch_exists then (
    ()
  ) else (
    match Refs.get_head_commit t.refs with
    | Some h -> Refs.set_branch t.refs branch h
    | None -> failwith "no commits yet"
  )

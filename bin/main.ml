open Core
open Nit

let open_repo root = Repo.init root

let run root = function
  | [ "init" ] -> ignore (open_repo root : Repo.t) (* run init inside the project Nit should track *)
  | [ "commit"; "-m"; msg ] -> Repo.commit (open_repo root) msg
  | [ "branch"; name ] -> Repo.branch (open_repo root) name
  | [ "switch"; name ] -> Repo.switch (open_repo root) name
  | [ "merge"; name ] -> Repo.merge (open_repo root) name
  | _ -> failwith "usage: init | commit -m MSG | branch NAME | switch NAME | merge NAME"

let () =
  let cwd = Sys_unix.getcwd () in
  let args = List.tl_exn (Array.to_list (Sys.get_argv ())) in
  try run cwd args with
  | Failure msg ->
    eprintf "nit: %s\n" msg;
    exit 1
  | e ->
    eprintf "nit: unexpected error: %s\n" (Exn.to_string e);
    exit 1

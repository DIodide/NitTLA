open Core
open Test_helpers

let test name f =
  if not (with_env f) then failwith name;
  printf "ok: %s\n%!" name

let () =
  test "unborn main" (fun e ->
      match Nit.Verify.run e.root with Some [] -> true | _ -> false);
  test "linear history" (fun e ->
      Repo.commit e.repo "first";
      Repo.commit e.repo "second";
      match Nit.Verify.run e.root with
      | Some [ Commit _; Commit _ ] -> true
      | _ -> false);
  test "divergent merge and dirty working directory" (fun e ->
      let topic = "a'\"topic" in
      Repo.commit e.repo "base";
      Repo.branch e.repo topic;
      write_file e "left" "left";
      Repo.commit e.repo "left";
      Repo.switch e.repo topic;
      write_file e "right" "right";
      Repo.commit e.repo "right";
      Repo.switch e.repo "main";
      Repo.merge e.repo topic;
      write_file e "left" "unsaved";
      let before = Nit.History.extract e.root in
      let actions = Nit.Verify.run e.root |> Option.value_exn in
      List.exists actions ~f:(function Merge _ -> true | _ -> false)
      && Nit.History.equal before (Nit.History.extract e.root)
      && String.equal
           (In_channel.read_all (Filename.concat e.root "left"))
           "unsaved");
  test "two independent roots are unreachable" (fun e ->
      Repo.commit e.repo "first";
      Refs.set_head e.refs "topic";
      Repo.commit e.repo "second";
      Option.is_none (Nit.Verify.run e.root));
  test "malformed tip is an error" (fun e ->
      Refs.set_branch e.refs "main" (Hash.of_string "bad");
      Result.is_error (Or_error.try_with (fun () -> Nit.Verify.run e.root)));
  test "missing HEAD stays missing" (fun e ->
      let head = Filename.concat (nit_dir e.root) "HEAD" in
      Sys_unix.remove head;
      Result.is_error (Or_error.try_with (fun () -> Nit.Verify.run e.root))
      && not (Sys_unix.file_exists_exn head))

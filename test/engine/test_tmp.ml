(* The temporary directory of an engine test executable: [<name>.tmp], next to the
   executable, in the build tree. Not the system's ([/tmp] is a tmpfs here, whose files
   take memory: killed runs left gigabytes of spilled rows there). Queries over
   in-memory tables put their scratch files under it ({!Filename.get_temp_dir_name}).
   Emptied when the test starts (what a killed run left) and removed when it exits. One
   directory per executable: dune runs them at the same time. *)
let setup () =
  let dir = Filename.remove_extension Sys.executable_name ^ ".tmp" in
  Engine_exec.Scratch.remove_tree dir;
  Engine_exec.Scratch.mkdir_p dir;
  Filename.set_temp_dir_name dir;
  at_exit (fun () ->
      try Engine_exec.Scratch.remove_tree dir
      with Unix.Unix_error _ | Sys_error _ -> ())

(* Engine settings from the command line (domains, memory budget). *)
let apply ?domains ?memory () =
  Option.iter Engine.Config.set_domains domains;
  Option.iter
    (fun m ->
      match Engine.Config.parse_size m with
      | Some b -> Engine.Config.set_memory_budget (Some b)
      | None -> failwith ("invalid memory size " ^ m))
    memory

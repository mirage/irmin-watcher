(* [Irmin_watcher] is [Irmin_watcher_lwt] under its former name. *)
let () =
  if
    not
      (Irmin_watcher.v == Irmin_watcher_lwt.v
      && Irmin_watcher.hook == Irmin_watcher_lwt.hook
      && Irmin_watcher.mode = Irmin_watcher_lwt.mode)
  then failwith "Irmin_watcher differs from Irmin_watcher_lwt";
  let (_ : Irmin_watcher_lwt.stats) = Irmin_watcher.stats () in
  ()

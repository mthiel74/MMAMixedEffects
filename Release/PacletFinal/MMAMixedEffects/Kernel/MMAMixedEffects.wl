(* Context-mapped entry point.  Needs resolves a declared kernel context to a
   same-named file in the extension root; init.m only covers the legacy case
   where the context equals the paclet name, which no longer holds once the
   Paclet Repository prepends the publisher prefix to the context. *)
Get[FileNameJoin[{DirectoryName[$InputFileName], "PublicAPI.wl"}]]

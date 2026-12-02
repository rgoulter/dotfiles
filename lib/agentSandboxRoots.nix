{lib}: home: let
  substitute = builtins.replaceStrings ["@HOME@"] [home];

  parse = line: let
    fields = lib.splitString " " (lib.trim line);
  in {
    kind = builtins.elemAt fields 0;
    path = substitute (builtins.elemAt fields 1);
  };

  lines =
    builtins.filter
    (line: line != "" && !(lib.hasPrefix "#" line))
    (map lib.trim (lib.splitString "\n" (builtins.readFile ../agents/sandbox-roots.txt)));

  entries = map parse lines;
  ofKind = kind: map (entry: entry.path) (builtins.filter (entry: entry.kind == kind) entries);
in {
  workspace = ofKind "workspace";
  cache = ofKind "cache";
  all = map (entry: entry.path) entries;
  # roots.txt with @HOME@ expanded, for agent-run.
  rendered = substitute (builtins.readFile ../agents/sandbox-roots.txt);
}

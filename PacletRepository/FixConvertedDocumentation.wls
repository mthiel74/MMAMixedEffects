(* Repair documentation strings that the official existing-paclet converter
   does not currently rewrite. Run only inside the generated
   MarcoThiel/MMAMixedEffects copy, never against the signed-off source. *)

If[Length[$ScriptCommandLine] < 2,
  Print["Usage: wolframscript -file FixConvertedDocumentation.wls /path/to/MarcoThiel/MMAMixedEffects"];
  Exit[2]
];

root = ExpandFileName[Last[$ScriptCommandLine]];
expected = "MarcoThiel/MMAMixedEffects";
If[!FileExistsQ[FileNameJoin[{root, "PacletInfo.wl"}]] ||
    !StringContainsQ[
      ToString[Get[FileNameJoin[{root, "PacletInfo.wl"}]], InputForm], expected],
  Print["Refusing to modify a directory that is not the converted ", expected, " paclet: ", root];
  Exit[3]
];

docFiles = FileNames["*.nb", FileNameJoin[{root, "Documentation"}], Infinity];
oldContext = RegularExpression["(?<!MarcoThiel`)MMAMixedEffects`"];
rewrite[s_String] := StringReplace[s, {
  oldContext -> "MarcoThiel`MMAMixedEffects`",
  "paclet:MMAMixedEffects/" -> "paclet:MarcoThiel/MMAMixedEffects/",
  "PacletObject[\"MMAMixedEffects\"]" ->
    "PacletObject[\"MarcoThiel/MMAMixedEffects\"]",
  "\"paclet\" -> \"MMAMixedEffects\"" ->
    "\"paclet\" -> \"MarcoThiel/MMAMixedEffects\""
}];

results = Table[
  text = Quiet[Check[Import[file, "Text"], $Failed]];
  If[text === $Failed,
    <|"File" -> file, "Changed" -> False, "Status" -> "READ_FAILED"|>,
    changed = rewrite[text];
    If[changed =!= text, Export[file, changed, "Text"]];
    <|"File" -> file, "Changed" -> (changed =!= text), "Status" -> "OK"|>
  ],
  {file, docFiles}
];

remaining = Select[docFiles,
  StringContainsQ[Import[#, "Text"], {
    oldContext, "paclet:MMAMixedEffects/",
    "PacletObject[\"MMAMixedEffects\"]",
    "\"paclet\" -> \"MMAMixedEffects\""
  }] &];

Print["Documentation notebooks inspected: ", Length[docFiles]];
Print["Documentation notebooks changed: ",
  Count[results, a_Association /; TrueQ[Lookup[a, "Changed", False]]]];
Print["Unconverted documentation notebooks: ", remaining];
If[remaining === {}, Print["CONVERTED DOCUMENTATION: PASS"],
  Print["CONVERTED DOCUMENTATION: FAIL"]];
Exit[If[remaining === {}, 0, 1]];

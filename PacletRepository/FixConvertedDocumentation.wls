(* Repair documentation strings that the official existing-paclet converter
   does not currently rewrite. Run only inside the generated
   MarcoThiel/MMAMixedEffects copy, never against the signed-off source. *)

If[Length[$ScriptCommandLine] < 2,
  Print["Usage: wolframscript -file FixConvertedDocumentation.wls /path/to/MarcoThiel/MMAMixedEffects"];
  Exit[2]
];

root = ExpandFileName[Last[$ScriptCommandLine]];
expected = "MarcoThiel/MMAMixedEffects";
pacletInfoFile = FileNameJoin[{root, "PacletInfo.wl"}];
If[!FileExistsQ[pacletInfoFile] ||
    !StringContainsQ[
      ToString[Get[pacletInfoFile], InputForm], expected],
  Print["Refusing to modify a directory that is not the converted ", expected, " paclet: ", root];
  Exit[3]
];

publicSymbols = {
  "MarcoThiel`MMAMixedEffects`MixedEffectsModelFit",
  "MarcoThiel`MMAMixedEffects`GeneralizedMixedEffectsModelFit",
  "MarcoThiel`MMAMixedEffects`NonlinearMixedEffectsModelFit",
  "MarcoThiel`MMAMixedEffects`MixedEffectsModel",
  "MarcoThiel`MMAMixedEffects`MixedEffectsFamily",
  "MarcoThiel`MMAMixedEffects`NestedGrouping"
};

(* The Repository checker requires every documented public symbol to be
   declared explicitly in the Kernel extension. The current existing-paclet
   converter qualifies contexts but does not add this declaration. *)
pacletInfo = Get[pacletInfoFile];
pacletInfo = pacletInfo /. HoldPattern[PacletObject[metadata_Association]] :>
  PacletObject[ReplacePart[metadata, "Extensions" ->
    (Lookup[metadata, "Extensions", {}] /.
      kernel : {"Kernel", ___Rule} :>
        Append[
          DeleteCases[kernel, HoldPattern["Symbols" -> _]],
          "Symbols" -> publicSymbols])]];
Put[pacletInfo, pacletInfoFile];

docFiles = FileNames["*.nb", FileNameJoin[{root, "Documentation"}], Infinity];
oldContext = RegularExpression["(?<!MarcoThiel`)MMAMixedEffects`"];
oldDocURI = RegularExpression[
  "(?<!MarcoThiel/)MMAMixedEffects/(?=(?:ref|guide|tutorial)/)"];
oldPacletNameCell = RegularExpression[
  "Cell\\[\"MMAMixedEffects\",\\s*\"Categorization\",\\s*CellLabel\\s*->\\s*\"Paclet Name\"\\]"];
oldPacletTag = RegularExpression[
  "\"Paclet\"\\s*->\\s*\"MMAMixedEffects\""];
oldPacletObjectRowBox =
  "RowBox[{\"PacletObject\", \"[\", \"\\\"MMAMixedEffects\\\"\", \"]\"}]";
rewrite[s_String] := StringReplace[s, {
  oldContext -> "MarcoThiel`MMAMixedEffects`",
  "paclet:MMAMixedEffects/" -> "paclet:MarcoThiel/MMAMixedEffects/",
  oldDocURI -> "MarcoThiel/MMAMixedEffects/",
  oldPacletNameCell ->
    "Cell[\"MarcoThiel/MMAMixedEffects\", \"Categorization\", CellLabel -> \"Paclet Name\"]",
  oldPacletTag -> "\"Paclet\" -> \"MarcoThiel/MMAMixedEffects\"",
  oldPacletObjectRowBox ->
    "RowBox[{\"PacletObject\", \"[\", \"\\\"MarcoThiel/MMAMixedEffects\\\"\", \"]\"}]",
  "PacletObject[\"MMAMixedEffects\"]" ->
    "PacletObject[\"MarcoThiel/MMAMixedEffects\"]",
  "\"paclet\" -> \"MMAMixedEffects\"" ->
    "\"paclet\" -> \"MarcoThiel/MMAMixedEffects\""
}];

results = Table[
  (* Notebook files are textual Wolfram expressions. Reading their source
     string avoids a costly front-end-style notebook import for this purely
     lexical namespace repair. *)
  text = Quiet[Check[Import[file, "String"], $Failed]];
  If[text === $Failed,
    <|"File" -> file, "Changed" -> False, "Status" -> "READ_FAILED"|>,
    changed = rewrite[text];
    If[changed =!= text, Export[file, changed, "String"]];
    <|"File" -> file, "Changed" -> (changed =!= text), "Status" -> "OK"|>
  ],
  {file, docFiles}
];

remaining = Select[docFiles,
  StringContainsQ[Import[#, "String"], {
    oldContext, "paclet:MMAMixedEffects/", oldDocURI,
    oldPacletNameCell, oldPacletTag, oldPacletObjectRowBox,
    "PacletObject[\"MMAMixedEffects\"]",
    "\"paclet\" -> \"MMAMixedEffects\""
  }] &];

Print["Documentation notebooks inspected: ", Length[docFiles]];
Print["Documentation notebooks changed: ",
  Count[results, a_Association /; TrueQ[Lookup[a, "Changed", False]]]];
Print["Declared public symbols: ", Length[publicSymbols]];
Print["Unconverted documentation notebooks: ", remaining];
If[remaining === {}, Print["CONVERTED DOCUMENTATION: PASS"],
  Print["CONVERTED DOCUMENTATION: FAIL"]];
Exit[If[remaining === {}, 0, 1]];

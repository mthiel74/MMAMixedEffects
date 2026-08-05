(* Deterministically apply the namespace conversion performed by the Paclet
   Repository's existing-paclet converter.  This is a headless fallback for
   converter versions whose documentation rename phase requires a front end.

   Run only on a disposable copy of the unqualified source paclet. *)

If[Length[$ScriptCommandLine] < 2,
  Print["Usage: wolframscript -file ConvertRepositoryCandidate.wls ",
    "/path/to/copied/MMAMixedEffects"];
  Exit[2]
];

root = ExpandFileName[Last[$ScriptCommandLine]];
pacletInfoFile = FileNameJoin[{root, "PacletInfo.wl"}];
loaderFile = FileNameJoin[{root, "Kernel", "MMAMixedEffects.wl"}];
If[!DirectoryQ[root] || !FileExistsQ[pacletInfoFile] ||
    !FileExistsQ[loaderFile],
  Print["Refusing to convert an incomplete candidate: ", root]; Exit[3]];

info = Quiet[Check[Get[pacletInfoFile], $Failed]];
metadata = If[Head[info] === PacletObject,
  Quiet[Check[info["PacletInfo"], Missing["NotFound"]]],
  Missing["NotFound"]];
If[!AssociationQ[metadata] || Lookup[metadata, "Version", None] =!= "1.2.2" ||
    !MemberQ[{"MMAMixedEffects", "MarcoThiel/MMAMixedEffects"},
      Lookup[metadata, "Name", None]],
  Print["Candidate PacletInfo is not the expected 1.2.2 source: ",
    InputForm[metadata]]; Exit[4]];

publicContext = "MarcoThiel`MMAMixedEffects`";
publicSymbols = publicContext <> # & /@ {
  "MixedEffectsModelFit", "GeneralizedMixedEffectsModelFit",
  "NonlinearMixedEffectsModelFit", "MixedEffectsModel",
  "MixedEffectsFamily", "NestedGrouping"
};

extensions = Lookup[metadata, "Extensions", {}] /.
  kernel : {"Kernel", rules___Rule} :>
    Join[{"Kernel"},
      DeleteCases[{rules}, HoldPattern[("Context" | "Symbols") -> _]],
      {"Context" -> {publicContext}, "Symbols" -> publicSymbols}];

metadata = Join[metadata, <|
  "Name" -> "MarcoThiel/MMAMixedEffects",
  "PublisherID" -> "MarcoThiel",
  "PrimaryContext" -> publicContext,
  "Extensions" -> extensions
|>];
Put[PacletObject[metadata], pacletInfoFile];

oldContext = RegularExpression["(?<!MarcoThiel`)MMAMixedEffects`"];
textFiles = Join[
  FileNames["*.wl", FileNameJoin[{root, "Kernel"}]],
  FileNames["*.m", FileNameJoin[{root, "Kernel"}]],
  Select[{FileNameJoin[{root, "README.md"}]}, FileExistsQ]
];
results = Table[
  text = Quiet[Check[Import[file, "String"], $Failed]];
  If[text === $Failed,
    <|"File" -> file, "Status" -> "READ_FAILED"|>,
    changed = StringReplace[text, oldContext -> publicContext];
    If[changed =!= text, Export[file, changed, "String"]];
    <|"File" -> file, "Status" -> "OK",
      "Changed" -> (changed =!= text)|>
  ],
  {file, textFiles}
];

remaining = Select[textFiles,
  StringContainsQ[Import[#, "String"], oldContext] &];
checks = <|
  "Name" -> (metadata["Name"] === "MarcoThiel/MMAMixedEffects"),
  "Version" -> (metadata["Version"] === "1.2.2"),
  "Context" -> (metadata["PrimaryContext"] === publicContext),
  "Symbols" -> (Length[publicSymbols] === 6),
  "Loader" -> FileExistsQ[loaderFile],
  "UnqualifiedKernelFiles" -> remaining
|>;
Print[InputForm[checks]];
If[And @@ Lookup[checks, {"Name", "Version", "Context", "Symbols", "Loader"}] &&
    remaining === {},
  Print["REPOSITORY NAMESPACE CONVERSION: PASS"]; Exit[0],
  Print["REPOSITORY NAMESPACE CONVERSION: FAIL"]; Exit[1]];

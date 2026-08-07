(* A short, repeatable regression gate for the original public functionality.
   The complete RunAllTests.wls gate remains authoritative. *)
testDirectory = DirectoryName[ExpandFileName[$InputFileName]];
testFiles = FileNameJoin[{testDirectory, #}] & /@ {
  "PublicAPITests.wlt",
  "PublicNonlinearTests.wlt",
  "InferenceTests.wlt"
};

If[!And @@ (FileExistsQ /@ testFiles),
  Print["Missing spot-check files: ", Select[testFiles, !FileExistsQ[#] &]];
  Exit[2]
];

reports = Table[
  Print["Spot-checking ", FileNameTake[file], " ..."];
  FileNameTake[file] -> TestReport[file],
  {file, testFiles}
];
summary = Association@Map[Function[pair,
  With[{report = Last[pair]}, First[pair] -> <|
    "Succeeded" -> Length[report["TestsSucceeded"]],
    "Failed" -> Total[Length /@ Values[report["TestsFailed"]]]
  |>]], reports];

succeeded = Total[Lookup[Values[summary], "Succeeded"]];
failed = Total[Lookup[Values[summary], "Failed"]];
Print[InputForm[summary]];
Print["Original-functionality spot checks: ", succeeded,
  " succeeded; ", failed, " failed."];
If[succeeded === 96 && failed === 0, Exit[0], Exit[1]];

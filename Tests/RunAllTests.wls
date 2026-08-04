(* Run every current native Wolfram verification test from a clean kernel. *)
testDirectory = DirectoryName[ExpandFileName[$InputFileName]];
testFiles = FileNameJoin[{testDirectory, #}] & /@ {
  "GaussianEngineTests.wlt",
  "GeneralizedEngineTests.wlt",
  "AdvancedFamiliesTests.wlt",
  "NonlinearEngineTests.wlt",
  "InferenceTests.wlt",
  "PublicAPITests.wlt",
  "PublicNonlinearTests.wlt",
  "PublicReferenceRegression.wlt",
  "PublicNonlinearReferenceTests.wlt",
  "PublicInferenceReferenceTests.wlt",
  "AdditionalReferenceComparisonTests.wlt"
};

If[!And @@ (FileExistsQ /@ testFiles),
  Print["Missing test files: ", Select[testFiles, !FileExistsQ[#] &]];
  Exit[2]
];

reports = Table[
  Print["Running ", FileNameTake[file], " ..."];
  FileNameTake[file] -> TestReport[file],
  {file, testFiles}
];

summary = Association@Map[Function[pair,
  With[{report = Last[pair]}, First[pair] -> <|
    "Succeeded" -> Length[report["TestsSucceeded"]],
    "Failed" -> Total[Length /@ Values[report["TestsFailed"]]]
  |>]], reports];

Print[InputForm[summary]];
failed = Total[Lookup[Values[summary], "Failed"]];
succeeded = Total[Lookup[Values[summary], "Succeeded"]];
Print["Native verification total: ", succeeded, " succeeded; ", failed, " failed."];
If[failed == 0 && succeeded > 0, Exit[0], Exit[1]];

(* Run every current native Wolfram verification test from a clean kernel. *)
testDirectory = DirectoryName[ExpandFileName[$InputFileName]];
testFiles = FileNameJoin[{testDirectory, #}] & /@ {
  "GaussianEngineTests.wlt",
  "GeneralizedEngineTests.wlt",
  "AdvancedFamiliesTests.wlt",
  "NonlinearEngineTests.wlt",
  "InferenceTests.wlt",
  "PublicAPITests.wlt",
  "TreatmentTimeInteractionTests.wlt",
  "TreatmentTimeRobustnessTests.wlt",
  "HardeningTests.wlt",
  "PublicNonlinearTests.wlt",
  "PublicReferenceRegression.wlt",
  "PublicNonlinearReferenceTests.wlt",
  "PublicInferenceReferenceTests.wlt"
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

(* Wolfram 15.0 can stall when the lightweight CSV-only .wlt file follows
   the computational suites in the same MUnit kernel. Validate those same 18
   stored-reference assertions directly from UTF-8 bytes instead. *)
comparisonFile = FileNameJoin[{testDirectory, "..", "Validation",
  "additional-reference-comparison.csv"}];
comparisonExpected = {
  "machines-worker-block", "oats-split-plot", "pixel-nested-slopes",
  "ovary-ar1", "wafer-deep-nesting", "dietox-pig-growth",
  "cbpp-proportion-weights", "cbpp-observation-overdispersion",
  "glmmadaptive-binary", "glmmadaptive-poisson", "salamanders-nb2",
  "salamanders-poisson", "co2-asymptotic-uptake",
  "indometh-biexponential", "muscle-michaelis-menten", "theoph-oral-pk",
  "dnase-logistic-boundary", "chickweight-logistic-growth"
};
comparisonBytes = Quiet[BinaryReadList[comparisonFile]];
comparisonLines = If[ListQ[comparisonBytes],
  Select[StringSplit[FromCharacterCode[comparisonBytes, "UTF-8"],
    {"\r\n", "\n"}], StringLength[#] > 0 &], {}];
comparisonRaw = StringSplit[#, ","] & /@ comparisonLines;
comparisonRows = Map[Function[row, <|
    "Example" -> row[[1]], "Converged" -> row[[14]], "Status" -> row[[15]]|>],
  Select[Rest[comparisonRaw], Length[#] >= 15 &]];
comparisonResults = Map[Function[example,
  With[{row = SelectFirst[comparisonRows,
      Lookup[#, "Example", ""] === example &, Missing["NotFound"]]},
    AssociationQ[row] &&
      MemberQ[{"PASS", "QUALIFIED_PASS"}, Lookup[row, "Status", "FAIL"]] &&
      MemberQ[{True, "True", "TRUE"}, Lookup[row, "Converged", False]]
  ]], comparisonExpected];
summary = Append[summary, "AdditionalReferenceComparisonTests.wlt" -> <|
  "Succeeded" -> Count[comparisonResults, True],
  "Failed" -> Count[comparisonResults, Except[True]]|>];

Print[InputForm[summary]];
failed = Total[Lookup[Values[summary], "Failed"]];
succeeded = Total[Lookup[Values[summary], "Succeeded"]];
Print["Native verification total: ", succeeded, " succeeded; ", failed, " failed."];
If[failed == 0 && succeeded > 0, Exit[0], Exit[1]];

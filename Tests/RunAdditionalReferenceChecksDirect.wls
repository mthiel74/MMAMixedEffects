(* Deterministic stored-reference gate. This avoids a Wolfram 15.0 MUnit
   runner stall observed when the lightweight CSV-only .wlt file follows the
   computational test suites in the same kernel. *)

testDirectory = DirectoryName[ExpandFileName[$InputFileName]];
comparisonFile = FileNameJoin[{testDirectory, "..", "Validation",
  "additional-reference-comparison.csv"}];
expected = {
  "machines-worker-block", "oats-split-plot", "pixel-nested-slopes",
  "ovary-ar1", "wafer-deep-nesting", "dietox-pig-growth",
  "cbpp-proportion-weights", "cbpp-observation-overdispersion",
  "glmmadaptive-binary", "glmmadaptive-poisson", "salamanders-nb2",
  "salamanders-poisson", "co2-asymptotic-uptake",
  "indometh-biexponential", "muscle-michaelis-menten", "theoph-oral-pk",
  "dnase-logistic-boundary", "chickweight-logistic-growth"
};

bytes = Quiet[BinaryReadList[comparisonFile]];
lines = If[ListQ[bytes],
  Select[StringSplit[FromCharacterCode[bytes, "UTF-8"], {"\r\n", "\n"}],
    StringLength[#] > 0 &], {}];
raw = StringSplit[#, ","] & /@ lines;
If[Length[raw] < 2 || Length[First[raw]] < 15,
  WriteString["stdout", "Could not read stored-reference comparison CSV.\n"];
  Exit[2]
];
rows = Map[Function[row, <|
    "Example" -> row[[1]], "Converged" -> row[[14]], "Status" -> row[[15]]|>],
  Select[Rest[raw], Length[#] >= 15 &]];

result = AssociationMap[Function[example,
  With[{row = SelectFirst[rows,
      Lookup[#, "Example", ""] === example &, Missing["NotFound"]]},
    AssociationQ[row] &&
      MemberQ[{"PASS", "QUALIFIED_PASS"}, Lookup[row, "Status", "FAIL"]] &&
      MemberQ[{True, "True", "TRUE"}, Lookup[row, "Converged", False]]
  ]], expected];

Scan[WriteString["stdout", #1 <> ": " <> ToString[#2] <> "\n"] & @@ # &,
  Normal[result]];
succeeded = Count[Values[result], True];
failed = Length[result] - succeeded;
WriteString["stdout", "Additional stored-reference checks: " <>
  ToString[succeeded] <> " succeeded; " <> ToString[failed] <> " failed.\n"];
If[failed == 0, Exit[0], Exit[1]];

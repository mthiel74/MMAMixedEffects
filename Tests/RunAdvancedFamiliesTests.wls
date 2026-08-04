testDirectory = DirectoryName[$InputFileName];
originalDirectory = Directory[];
SetDirectory[testDirectory];
report = TestReport[{"AdvancedFamiliesTests.wlt"}];
SetDirectory[originalDirectory];
succeededCount = Length[report["TestsSucceeded"]];
failedCount = Total[Length /@ Values[report["TestsFailed"]]];
Print["Advanced-family tests succeeded: ", succeededCount,
  "; failed: ", failedCount];
If[failedCount > 0, Print[InputForm[report["TestsFailed"]]]];
If[failedCount === 0 && succeededCount > 0, Exit[0], Exit[1]];

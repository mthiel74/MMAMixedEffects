report = TestReport[FileNameJoin[{DirectoryName[$InputFileName],
    "PublicReferenceRegression.wlt"}]];
Print["Public reference tests succeeded: ", report["TestsSucceededCount"],
  "; failed: ", report["TestsFailedCount"]];
If[report["TestsFailedCount"] > 0,
  Print[InputForm[report["TestsFailed"]]]; Exit[1], Exit[0]];

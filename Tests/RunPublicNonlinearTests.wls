report = TestReport[FileNameJoin[{DirectoryName[$InputFileName],
    "PublicNonlinearTests.wlt"}]];
Print["Public nonlinear tests succeeded: ", report["TestsSucceededCount"],
  "; failed: ", report["TestsFailedCount"]];
If[report["TestsFailedCount"] > 0,
  Print[InputForm[report["TestsFailed"]]]; Exit[1], Exit[0]];

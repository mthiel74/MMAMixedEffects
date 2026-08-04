(* Run one verification file in a clean Wolfram kernel.
   Set MMA_MIXED_EFFECTS_TEST_FILE to a path relative to the paclet root. *)

testFile = Environment["MMA_MIXED_EFFECTS_TEST_FILE"];
If[!StringQ[testFile] || testFile === "" || !FileExistsQ[testFile],
  WriteString["stdout", "Missing test file: " <> ToString[InputForm[testFile]] <> "\n"];
  Exit[2]
];

started = AbsoluteTime[];
WriteString["stdout", "Running " <> FileNameTake[testFile] <> " ...\n"];
report = TestReport[testFile];
succeeded = Length[report["TestsSucceeded"]];
failed = Total[Length /@ Values[report["TestsFailed"]]];
elapsed = N[AbsoluteTime[] - started];
WriteString["stdout",
  FileNameTake[testFile] <> ": " <> ToString[succeeded] <> " succeeded; " <>
  ToString[failed] <> " failed; " <> ToString[NumberForm[elapsed, {8, 1}]] <> " seconds.\n"
];
If[failed == 0 && succeeded > 0, Exit[0], Exit[1]];

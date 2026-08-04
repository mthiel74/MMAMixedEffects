demoDirectory = DirectoryName[ExpandFileName[$InputFileName]];
path = FileNameJoin[{demoDirectory, "MMAMixedEffectsDemo.nb"}];

If[!FileExistsQ[path], Print["DEMO CHECK: missing notebook"]; Exit[2]];
notebook = Get[path];
If[Head[notebook] =!= Notebook, Print["DEMO CHECK: invalid notebook"]; Exit[3]];

tagging = TaggingRules /. Options[notebook, TaggingRules];
outputCount = Count[notebook, Cell[_, "Output", ___], Infinity];
graphicsCount = Count[notebook, _GraphicsBox, Infinity];
inputCount = Count[notebook, Cell[_, "Input", ___], Infinity];
badPatterns = {"Missing[KeyAbsent", "StringJoin::", "MixedEffectsModelFit::data",
  "NonlinearMixedEffectsModelFit::data", "$Failed"};
text = ToString[notebook, InputForm];
bad = Select[badPatterns, StringContainsQ[text, #] &];

report = <|
  "Version" -> Lookup[tagging, "MMAMixedEffectsVersion", Missing[]],
  "FeatureExamples" -> Lookup[tagging, "FeatureExamples", Missing[]],
  "ValidationExamples" -> Lookup[tagging, "ValidationExamples", Missing[]],
  "InputCells" -> inputCount, "OutputCells" -> outputCount,
  "GraphicsBoxes" -> graphicsCount, "ForbiddenText" -> bad,
  "Bytes" -> FileByteCount[path]|>;
Print[report];

pass = Lookup[tagging, "MMAMixedEffectsVersion", ""] === "1.2.1" &&
  Lookup[tagging, "FeatureExamples", 0] >= 15 && inputCount >= 20 &&
  outputCount >= 20 && graphicsCount >= 10 && bad === {};
If[pass, Print["DEMO NOTEBOOK: PASS"], Print["DEMO NOTEBOOK: FAIL"]];
Exit[If[pass, 0, 1]];

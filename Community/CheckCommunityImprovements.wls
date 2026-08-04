notebookPath = FileNameJoin[{DirectoryName[ExpandFileName[$InputFileName]],
  "MMAMixedEffectsCommunityPost.nb"}];
notebook = Get[notebookPath];
text = ToString[notebook, InputForm];
markers = {
  "SAME MEASUREMENTS", "Marco Thiel", "thirty-second map", "Who this is for",
  "Decision table", "Partial pooling", "weighted compromise", "R-to-Wolfram",
  "Random-structure grammar", "Nested versus crossed", "Residual structure",
  "ExcludedRowIndices", "Three prediction targets", "Mean-variance",
  "Orange growth", "Small-sample reference check", "Progress and benchmark",
  "Twenty-three core validated configurations", "Numerical architecture",
  "Your first fit in five lines"};
checks = AssociationMap[StringContainsQ[text, #] &, markers];
graphics = Length@Cases[notebook, _GraphicsBox | _Graphics3DBox | _RasterBox,
  Infinity];
outputs = Length@Cases[notebook, Cell[_, "Output", ___], Infinity];
Print[checks];
Print[<|"Graphics" -> graphics, "Outputs" -> outputs|>];
If[And @@ Values[checks] && graphics >= 10 && outputs >= 12,
  Print["COMMUNITY IMPROVEMENTS: PASS (20/20)"]; Exit[0],
  Print["COMMUNITY IMPROVEMENTS: FAIL"]; Exit[1]];

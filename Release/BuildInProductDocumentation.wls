Quiet[CloseKernels[]];
Unprotect[$ProcessorCount]; $ProcessorCount = 1; Protect[$ProcessorCount];
SetSystemOptions["ParallelOptions" -> "ParallelThreadNumber" -> 1];
packageRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
targetRoot = FileNameJoin[{packageRoot, "Release", "BuiltDocumentation"}];
If[!DirectoryQ[targetRoot], CreateDirectory[targetRoot,
  CreateIntermediateDirectories -> True]];
Needs["PacletTools`"];
result = PacletDocumentationBuild[packageRoot, targetRoot];
Print[result];
builtRoot = FileNameJoin[{targetRoot, "MMAMixedEffects", "Documentation",
  "English"}];
pages = FileNames["*.nb", builtRoot, Infinity];
Print["Built in-product documentation pages: ", Length[pages]];
If[Length[pages] < 7, Exit[2]];

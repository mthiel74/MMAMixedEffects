packageRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
targetDirectory = FileNameJoin[{packageRoot, "Release", "PacletFinal"}];
If[!DirectoryQ[targetDirectory], CreateDirectory[targetDirectory,
  CreateIntermediateDirectories -> True]];

Needs["PacletTools`"];
result = PacletTools`PacletBuild[packageRoot, targetDirectory];
Print[result];
archive = FileNameJoin[{targetDirectory, "MMAMixedEffects-1.2.1.paclet"}];
If[FailureQ[result] || !FileExistsQ[archive] || FileByteCount[archive] < 100000,
  Print["Paclet build failed or produced an incomplete archive."]; Exit[2]];
Print["Paclet archive: ", archive, " (", FileByteCount[archive], " bytes)"];

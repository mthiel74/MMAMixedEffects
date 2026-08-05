packageRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
targetDirectory = FileNameJoin[{packageRoot, "Release", "PacletFinal"}];
If[!DirectoryQ[targetDirectory], CreateDirectory[targetDirectory,
  CreateIntermediateDirectories -> True]];

Needs["PacletTools`"];
version = Lookup[First[Get[FileNameJoin[{packageRoot, "PacletInfo.wl"}]]],
  "Version"];
If[!StringQ[version],
  Print["Could not read Version from PacletInfo.wl."]; Exit[2]];
result = PacletTools`PacletBuild[packageRoot, targetDirectory];
Print[result];
archive = FileNameJoin[{targetDirectory,
  "MMAMixedEffects-" <> version <> ".paclet"}];
If[FailureQ[result] || !FileExistsQ[archive] || FileByteCount[archive] < 100000,
  Print["Paclet build failed or produced an incomplete archive."]; Exit[2]];
Print["Paclet archive: ", archive, " (", FileByteCount[archive], " bytes)"];

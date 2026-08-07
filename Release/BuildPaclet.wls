packageRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
targetDirectory = FileNameJoin[{packageRoot, "Release", "PacletFinal"}];
If[!DirectoryQ[targetDirectory], CreateDirectory[targetDirectory,
  CreateIntermediateDirectories -> True]];

(* Documentation indexes retain their build root. Build from an anonymous
   temporary path so a public archive never discloses the author's home or
   workspace path. Only paclet payload directories are staged. *)
stagingRoot = CreateDirectory[FileNameJoin[{$TemporaryDirectory,
  "MMAMixedEffectsBuild-" <> CreateUUID[]}]];
stagedSource = FileNameJoin[{stagingRoot, "source"}];
stagedOutput = FileNameJoin[{stagingRoot, "output"}];
CreateDirectory[stagedSource];
CreateDirectory[stagedOutput];
CopyFile[FileNameJoin[{packageRoot, "PacletInfo.wl"}],
  FileNameJoin[{stagedSource, "PacletInfo.wl"}]];
CopyDirectory[FileNameJoin[{packageRoot, "Kernel"}],
  FileNameJoin[{stagedSource, "Kernel"}]];
CopyDirectory[FileNameJoin[{packageRoot, "Documentation"}],
  FileNameJoin[{stagedSource, "Documentation"}]];

Needs["PacletTools`"];
version = Lookup[First[Get[FileNameJoin[{packageRoot, "PacletInfo.wl"}]]],
  "Version"];
If[!StringQ[version],
  Print["Could not read Version from PacletInfo.wl."]; Exit[2]];
result = PacletTools`PacletBuild[stagedSource, stagedOutput];
Print[result];
stagedArchive = FileNameJoin[{stagedOutput,
  "MMAMixedEffects-" <> version <> ".paclet"}];
stagedBuild = FileNameJoin[{stagedOutput, "MMAMixedEffects"}];
archive = FileNameJoin[{targetDirectory,
  "MMAMixedEffects-" <> version <> ".paclet"}];
If[FailureQ[result] || !FileExistsQ[stagedArchive] ||
    FileByteCount[stagedArchive] < 100000 || !DirectoryQ[stagedBuild],
  Print["Paclet build failed or produced an incomplete archive."]; Exit[2]];
CopyFile[stagedArchive, archive, OverwriteTarget -> True];
builtDirectory = FileNameJoin[{targetDirectory, "MMAMixedEffects"}];
If[DirectoryQ[builtDirectory],
  DeleteDirectory[builtDirectory, DeleteContents -> True]];
CopyDirectory[stagedBuild, builtDirectory];
DeleteDirectory[stagingRoot, DeleteContents -> True];
Print["Paclet archive: ", archive, " (", FileByteCount[archive], " bytes)"];

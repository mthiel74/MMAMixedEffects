packageRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
pdfDirectory = FileNameJoin[{packageRoot, "Release", "PDF"}];
builtDocumentationDirectory = FileNameJoin[{packageRoot, "Release",
    "BuiltDocumentation", "MMAMixedEffects", "Documentation", "English"}];
If[!DirectoryQ[pdfDirectory], CreateDirectory[pdfDirectory,
  CreateIntermediateDirectories -> True]];

notebooks = {
  "MMAMixedEffectsDemo" -> FileNameJoin[{packageRoot, "Demo",
      "MMAMixedEffectsDemo.nb"}],
  "MMAMixedEffectsCommunityPost" -> FileNameJoin[{packageRoot, "Community",
      "MMAMixedEffectsCommunityPost.nb"}],
  "MixedEffectsModelFit" -> FileNameJoin[{builtDocumentationDirectory,
      "ReferencePages", "Symbols", "MixedEffectsModelFit.nb"}],
  "GeneralizedMixedEffectsModelFit" -> FileNameJoin[{builtDocumentationDirectory,
      "ReferencePages", "Symbols",
      "GeneralizedMixedEffectsModelFit.nb"}],
  "NonlinearMixedEffectsModelFit" -> FileNameJoin[{builtDocumentationDirectory,
      "ReferencePages", "Symbols",
      "NonlinearMixedEffectsModelFit.nb"}],
  "MixedEffectsModel" -> FileNameJoin[{builtDocumentationDirectory,
      "ReferencePages", "Symbols", "MixedEffectsModel.nb"}],
  "MixedEffectsFamily" -> FileNameJoin[{builtDocumentationDirectory,
      "ReferencePages", "Symbols", "MixedEffectsFamily.nb"}],
  "NestedGrouping" -> FileNameJoin[{builtDocumentationDirectory,
      "ReferencePages", "Symbols", "NestedGrouping.nb"}],
  "MMAMixedEffectsGuide" -> FileNameJoin[{builtDocumentationDirectory,
      "Guides", "MMAMixedEffects.nb"}]
};

If[!And @@ (FileExistsQ[Last[#]] & /@ notebooks),
  Print["Missing notebook input: ", Select[notebooks, !FileExistsQ[Last[#]] &]];
  Exit[2]];

UsingFrontEnd[Do[
  name = First[item]; source = Last[item];
  target = FileNameJoin[{pdfDirectory, name <> ".pdf"}];
  notebook = NotebookOpen[source, Visible -> False];
  If[Head[notebook] =!= NotebookObject,
    Print["Could not open ", source]; Exit[3]];
  SetOptions[notebook, PrintingOptions -> {
    "PaperSize" -> {595., 842.},
    "PrintingMargins" -> {{36., 36.}, {54., 54.}},
    "PrintCellBrackets" -> False,
    "PrintRegistrationMarks" -> False,
    "PrintMultipleHorizontalPages" -> False},
    PageFooters -> {{None, None, None}, {None, None, None}}];
  Quiet[Check[NotebookPrint[notebook, target],
    NotebookClose[notebook]; Print["PDF export failed for ", source]; Exit[4]]];
  NotebookClose[notebook];
  If[!FileExistsQ[target] || FileByteCount[target] < 1000,
    Print["PDF missing or too small: ", target]; Exit[5]];
  Print["Saved ", target, " (", FileByteCount[target], " bytes)"],
  {item, notebooks}]];

Print["PDF count: ", Length[FileNames["*.pdf", pdfDirectory]]];
Exit[0];

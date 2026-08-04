packageRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
source = FileNameJoin[{packageRoot, "Community",
    "MMAMixedEffectsCommunityPost.nb"}];
target = FileNameJoin[{packageRoot, "Release", "PDF",
    "MMAMixedEffectsCommunityPost.pdf"}];

If[!FileExistsQ[source], Print["Missing Community notebook: ", source]; Exit[2]];

UsingFrontEnd[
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
];

If[!FileExistsQ[target] || FileByteCount[target] < 1000,
  Print["PDF missing or too small: ", target]; Exit[5]];
Print["Saved ", target, " (", FileByteCount[target], " bytes)"];
Exit[0];

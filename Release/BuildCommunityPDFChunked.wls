(* Export the large evaluated Community notebook one top-level section at a
   time, then merge. Whole-notebook pagination can exhibit superlinear CPU use
   in the desktop front end; bounded chunks make progress observable and keep
   a single slow section diagnosable. *)

packageRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
source = FileNameJoin[{packageRoot, "Community",
    "MMAMixedEffectsCommunityPost.nb"}];
target = FileNameJoin[{packageRoot, "Release", "PDF",
    "MMAMixedEffectsCommunityPost.pdf"}];
chunkDirectory = FileNameJoin[{packageRoot, "tmp", "community-pdf-chunks"}];

If[!FileExistsQ[source], Print["Missing Community notebook: ", source]; Exit[2]];
If[DirectoryQ[chunkDirectory], DeleteDirectory[chunkDirectory, DeleteContents -> True]];
CreateDirectory[chunkDirectory, CreateIntermediateDirectories -> True];

notebookExpression = UsingFrontEnd[Quiet[Check[
  notebookObject = NotebookOpen[source, Visible -> False];
  If[Head[notebookObject] =!= NotebookObject, $Failed,
    parsed = NotebookGet[notebookObject];
    NotebookClose[notebookObject];
    parsed], $Failed]]];
If[Head[notebookExpression] =!= Notebook,
  Print["Could not read notebook expression: ", source]; Exit[3]];

parts = List @@ notebookExpression;
cells = First[parts];
notebookOptions = Rest[parts];
sectionPositions = Flatten@Position[cells, Cell[_, "Section", ___], {1}];
starts = DeleteDuplicates@Join[{1}, sectionPositions];
ends = Append[Rest[starts] - 1, Length[cells]];
chunks = MapThread[Take[cells, {#1, #2}] &, {starts, ends}];

printing = PrintingOptions -> {
  "PaperSize" -> {595., 842.},
  "PrintingMargins" -> {{36., 36.}, {54., 54.}},
  "PrintCellBrackets" -> False,
  "PrintRegistrationMarks" -> False,
  "PrintMultipleHorizontalPages" -> False};

chunkPaths = Table[
  path = FileNameJoin[{chunkDirectory,
      "community-" <> IntegerString[i, 10, 2] <> ".pdf"}];
  chunkNotebook = Apply[Notebook,
    Join[{chunks[[i]]}, notebookOptions, {printing,
      PageFooters -> {{None, None, None}, {None, None, None}}}]];
  Print["Exporting Community PDF chunk ", i, "/", Length[chunks],
    " (", Length[chunks[[i]]], " cells)..."];
  result = UsingFrontEnd[Quiet[Check[Export[path, chunkNotebook, "PDF"], $Failed]]];
  If[result === $Failed || !FileExistsQ[path] || FileByteCount[path] < 500,
    Print["Chunk export failed: ", path]; Exit[10 + i]];
  Print["Saved chunk ", i, " (", FileByteCount[path], " bytes)"];
  path,
  {i, Length[chunks]}
];

merge = RunProcess[Join[{"/opt/homebrew/bin/pdfunite"}, chunkPaths, {target}]];
If[merge["ExitCode"] =!= 0 || !FileExistsQ[target] || FileByteCount[target] < 1000,
  Print["PDF merge failed: ", merge["StandardError"]]; Exit[40]];

Print["Saved merged Community PDF: ", target, " (",
  FileByteCount[target], " bytes, ", Length[chunks], " chunks)"];
Exit[0];

(* Export the follow-up notebook in bounded top-level sections. Whole-notebook
   PDF pagination can scale pathologically in a headless Wolfram kernel. *)
ClearAll[exportTreatmentTimePDF];

exportTreatmentTimePDF[notebook_Notebook, outPDF_String] := Module[
  {parts, cells, notebookOptions, sectionPositions, starts, ends, chunks,
   printing, temporaryDirectory, chunkPDFs, path, chunkNotebook, result,
   pdfUnite, merge},
  parts = List @@ notebook;
  cells = First[parts];
  notebookOptions = Rest[parts];
  sectionPositions = Flatten@Position[cells, Cell[_, "Section", ___], {1}];
  (* Pair adjacent short sections. This preserves bounded pagination while
     avoiding a mostly blank page after every top-level heading. *)
  starts = If[sectionPositions === {}, {1},
    Join[{1}, sectionPositions[[1 ;; ;; 2]]]];
  ends = Append[Rest[starts] - 1, Length[cells]];
  chunks = MapThread[Take[cells, {#1, #2}] &, {starts, ends}];
  temporaryDirectory = CreateDirectory[FileNameJoin[{$TemporaryDirectory,
      "MMAMixedEffectsTreatmentTimePDF-" <> CreateUUID[]}]];
  printing = PrintingOptions -> {
    "PaperSize" -> {595., 842.},
    "PrintingMargins" -> {{36., 36.}, {54., 54.}},
    "PrintCellBrackets" -> False,
    "PrintRegistrationMarks" -> False,
    "PrintMultipleHorizontalPages" -> False};

  chunkPDFs = Table[
    path = FileNameJoin[{temporaryDirectory,
        "section-" <> IntegerString[index, 10, 2] <> ".pdf"}];
    chunkNotebook = Apply[Notebook, Join[{chunks[[index]]}, notebookOptions,
      {printing, PageFooters -> {{None, None, None}, {None, None, None}}}]];
    Print["Exporting PDF section ", index, "/", Length[chunks],
      " (", Length[chunks[[index]]], " cells)..."];
    result = Quiet@Check[Export[path, chunkNotebook, "PDF"], $Failed];
    If[result === $Failed || !FileExistsQ[path] || FileByteCount[path] < 500,
      Print["PDF section export failed: ", path];
      DeleteDirectory[temporaryDirectory, DeleteContents -> True];
      Return[$Failed]];
    Print["Saved PDF section ", index, " (", FileByteCount[path],
      " bytes)"];
    path,
    {index, Length[chunks]}];

  pdfUnite = SelectFirst[
    DeleteDuplicates@Select[{FindExecutable["pdfunite"],
      "/opt/homebrew/bin/pdfunite", "/usr/local/bin/pdfunite"}, StringQ],
    FileExistsQ, Missing["NotFound"]];
  If[MissingQ[pdfUnite],
    Print["Could not find pdfunite to merge the Wolfram-rendered sections."];
    DeleteDirectory[temporaryDirectory, DeleteContents -> True];
    Return[$Failed]];
  If[FileExistsQ[outPDF], DeleteFile[outPDF]];
  merge = RunProcess[Join[{pdfUnite}, chunkPDFs, {outPDF}]];
  If[merge["ExitCode"] =!= 0 || !FileExistsQ[outPDF] ||
      FileByteCount[outPDF] < 1000,
    Print["PDF merge failed: ", merge["StandardError"]];
    DeleteDirectory[temporaryDirectory, DeleteContents -> True];
    Return[$Failed]];
  DeleteDirectory[temporaryDirectory, DeleteContents -> True];
  outPDF
];

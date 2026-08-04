(* Split the large textual notebook without first parsing its embedded raster
   expressions, export one bounded section at a time, and merge the PDFs. *)

packageRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
source = FileNameJoin[{packageRoot, "Community",
    "MMAMixedEffectsCommunityPost.nb"}];
target = FileNameJoin[{packageRoot, "Release", "PDF",
    "MMAMixedEffectsCommunityPost.pdf"}];
chunkDirectory = FileNameJoin[{packageRoot, "tmp", "community-pdf-raw-chunks"}];
splitter = FileNameJoin[{packageRoot, "Release", "SplitCommunityNotebook.py"}];
hero = FileNameJoin[{packageRoot, "Demo", "MMAMixedEffectsHero.png"}];

If[DirectoryQ[chunkDirectory],
  DeleteDirectory[chunkDirectory, DeleteContents -> True]];
CreateDirectory[chunkDirectory, CreateIntermediateDirectories -> True];
split = RunProcess[{"/opt/homebrew/bin/python3", splitter, source, chunkDirectory,
    "--hero-image", hero, "--single-chunk"}];
Print[split["StandardOutput"]];
If[split["ExitCode"] =!= 0,
  Print["Notebook split failed: ", split["StandardError"]]; Exit[2]];

chunkNotebooks = Sort[FileNames["community-*.nb", chunkDirectory]];
If[chunkNotebooks === {}, Print["No notebook chunks were created."]; Exit[3]];
printing = PrintingOptions -> {
  "PaperSize" -> {595., 842.},
  "PrintingMargins" -> {{36., 36.}, {54., 54.}},
  "PrintCellBrackets" -> False,
  "PrintRegistrationMarks" -> False,
  "PrintMultipleHorizontalPages" -> False};

chunkPDFs = Table[
  pdf = FileNameJoin[{chunkDirectory,
      FileBaseName[chunkNotebooks[[i]]] <> ".pdf"}];
  Print["Exporting Community PDF chunk ", i, "/", Length[chunkNotebooks],
    " (", FileByteCount[chunkNotebooks[[i]]], " notebook bytes)..."];
  expression = Quiet[Check[Get[chunkNotebooks[[i]]], $Failed]];
  If[Head[expression] =!= Notebook,
    Print["Could not parse chunk: ", chunkNotebooks[[i]]]; Exit[10 + i]];
  expression = expression /. Notebook[c_, options___] :>
    Notebook[c, options, printing,
      PageFooters -> {{None, None, None}, {None, None, None}}];
  result = UsingFrontEnd[Quiet[Check[Export[pdf, expression, "PDF"], $Failed]]];
  If[result === $Failed || !FileExistsQ[pdf] || FileByteCount[pdf] < 500,
    Print["Chunk export failed: ", pdf]; Exit[30 + i]];
  Print["Saved chunk ", i, " (", FileByteCount[pdf], " bytes)"];
  pdf,
  {i, Length[chunkNotebooks]}];

merge = RunProcess[Join[{"/opt/homebrew/bin/pdfunite"}, chunkPDFs, {target}]];
If[merge["ExitCode"] =!= 0 || !FileExistsQ[target] || FileByteCount[target] < 1000,
  Print["PDF merge failed: ", merge["StandardError"]]; Exit[70]];
Print["Saved merged Community PDF: ", target, " (",
  FileByteCount[target], " bytes, ", Length[chunkPDFs], " chunks)"];
Exit[0];

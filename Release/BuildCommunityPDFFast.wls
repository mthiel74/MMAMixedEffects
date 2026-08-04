(* Direct expression-to-PDF export. This avoids NotebookPrint's pathological
   full-CPU pagination loop on the large evaluated Community notebook. *)

packageRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
source = FileNameJoin[{packageRoot, "Community",
    "MMAMixedEffectsCommunityPost.nb"}];
target = FileNameJoin[{packageRoot, "Release", "PDF",
    "MMAMixedEffectsCommunityPost.pdf"}];

If[!FileExistsQ[source], Print["Missing Community notebook: ", source]; Exit[2]];
notebookExpression = Quiet[Check[Get[source], $Failed]];
If[Head[notebookExpression] =!= Notebook,
  Print["Could not read notebook expression: ", source]; Exit[3]];

result = UsingFrontEnd[Quiet[Check[
  Export[target, notebookExpression, "PDF"], $Failed]]];
If[result === $Failed || !FileExistsQ[target] || FileByteCount[target] < 1000,
  Print["Direct PDF export failed: ", target]; Exit[4]];

Print["Saved ", target, " (", FileByteCount[target], " bytes)"];
Exit[0];


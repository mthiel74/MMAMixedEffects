communityDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[communityDirectory];
notebookFile = FileNameJoin[{communityDirectory,
  "MMAMixedEffectsTreatmentTimeFollowUp.nb"}];
pdfFile = FileNameJoin[{communityDirectory,
  "MMAMixedEffectsTreatmentTimeFollowUp.pdf"}];
originalNotebook = FileNameJoin[{communityDirectory,
  "MMAMixedEffectsCommunityPost.nb"}];
originalBuilder = FileNameJoin[{communityDirectory, "BuildCommunityPost.wls"}];

If[!And @@ (FileExistsQ /@ {notebookFile, pdfFile, originalNotebook,
      originalBuilder}),
  Print["Missing a required Community artifact."]; Exit[2]];

notebook = Quiet@Check[Get[notebookFile], $Failed];
If[Head[notebook] =!= Notebook,
  Print["The follow-up notebook could not be read."]; Exit[2]];

tagging = FirstCase[notebook,
  HoldPattern[TaggingRules -> rules_] :> rules, <||>, {1}];
styles = Cases[notebook, Cell[_, style_String, ___] :> style, Infinity];
textPayloads = Cases[notebook,
  Cell[payload_, style : ("Title" | "Subtitle" | "Subsubtitle" | "Section" |
      "Subsection" | "Text"), ___] :> HoldComplete[payload], Infinity];
inputPayloads = Cases[notebook,
  Cell[BoxData[payload_], "Input", ___] :> HoldComplete[payload], Infinity];
textDump = ToString[textPayloads, InputForm];
inputDump = ToString[inputPayloads, InputForm];
notebookDump = ToString[notebook, InputForm];
graphicsCount = Length@Cases[notebook,
  _Graphics | _Graphics3D | _Image | _GraphicsBox | _Graphics3DBox |
    _RasterBox, Infinity];

checks = <|
  "NotebookVersion" ->
    (Lookup[tagging, "MMAMixedEffectsVersion", None] === "1.2.4"),
  "Evaluated" ->
    (Lookup[tagging, "EvaluationStatus", None] === "Evaluated"),
  "OriginalMarkedUnmodified" ->
    TrueQ[Lookup[tagging, "OriginalCommunityNotebookModified", True] === False],
  "CrossLibraryComparisons" ->
    (Lookup[tagging, "CrossLibraryComparisonsPassed", 0] === 2),
  "SmallSampleComparisons" ->
    (Lookup[tagging, "SmallSampleComparisonsPassed", 0] === 4),
  "OriginalNotebookHash" ->
    (FileHash[originalNotebook, "SHA256"] ===
      FromDigits["dd7e7dad86e133fef519e86ba0b0e8ed98478528645b6061329ba11f67aea8ae", 16]),
  "OriginalBuilderHash" ->
    (FileHash[originalBuilder, "SHA256"] ===
      FromDigits["6d19f0bc9366b088dc48d67bdeb9873ad64e4d7b3be5b7e419f5675f60f0aa84", 16]),
  "Inputs" -> (Count[styles, "Input"] >= 5),
  "Outputs" -> (Count[styles, "Output"] >= 5),
  "Graphics" -> (graphicsCount >= 2),
  "NoSerializedTagBoxText" ->
    !StringContainsQ[textDump, "TagBox[InterpretationBox"],
  "LocalSourceLoader" ->
    StringContainsQ[notebookDump, "Kernel"] &&
      StringContainsQ[notebookDump, "PublicAPI.wl"],
  "LoaderBeforeFirstFit" -> With[
    {loader = StringPosition[inputDump, "PublicAPI.wl"],
     fit = StringPosition[inputDump, "MixedEffectsModelFit"]},
    loader =!= {} && fit =!= {} && loader[[1, 1]] < fit[[1, 1]]],
  "NoOnlinePacletInstall" ->
    !StringContainsQ[notebookDump, "PacletInstall"],
  "RequiredContent" -> And @@ (StringContainsQ[textDump, #] & /@ {
      "treatment changes with time", "seeded IID Gaussian draws",
      "Visit-specific estimands", "Checked independently in R and Python",
      "categorical visit", "Kenward-Roger", "normal Wald",
      "assigned at patient level", "sensitivity checks are evaluated"}),
  "PDFExists" -> (FileByteCount[pdfFile] > 100000)
|>;

Print[InputForm[checks]];
If[And @@ Values[checks],
  Print["TREATMENT-TIME FOLLOW-UP: PASS"]; Exit[0],
  Print["TREATMENT-TIME FOLLOW-UP: FAIL"]; Exit[1]];

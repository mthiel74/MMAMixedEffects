documentationRoot = DirectoryName[ExpandFileName[$InputFileName]];
symbolDirectory = FileNameJoin[{documentationRoot, "English", "ReferencePages", "Symbols"}];
files = Sort@FileNames["*.nb", symbolDirectory];
required = {"History", "CategorizationSection", "KeywordsSection",
  "TemplatesSection", "ObjectName", "Usage", "Notes", "SeeAlsoSection",
  "MoreAboutSection", "RelatedLinksSection",
  "ExamplesInitializationSection", "PrimaryExamplesSection",
  "ExtendedExamplesSection", "ExampleSection", "Input", "Output"};
forbidden = {"AnchorBarGrid", "ContextNameCell", "ObjectNameTranslation",
  "NotesSection", "HistorySection"};

results = Table[Module[{notebook, styles, graphicsCount, outputCount,
    metadataPosition, objectPosition, missing, unwanted, tutorialLinks},
  notebook = Get[file];
  styles = Cases[notebook, Cell[_, style_String, ___] :> style, Infinity];
  graphicsCount = Length@Cases[notebook,
    _Graphics | _Graphics3D | _Image | _GraphicsBox | _Graphics3DBox |
      _RasterBox, Infinity];
  outputCount = Count[styles, "Output"];
  metadataPosition = FirstPosition[styles, "History", {Infinity}][[1]];
  objectPosition = FirstPosition[styles, "ObjectName", {Infinity}][[1]];
  missing = Complement[required, DeleteDuplicates[styles]];
  unwanted = Intersection[forbidden, DeleteDuplicates[styles]];
  tutorialLinks = DeleteDuplicates@Cases[notebook,
    s_String /; StringContainsQ[s, "tutorial/"], Infinity];
  <|"File" -> FileNameTake[file], "MissingStyles" -> missing,
    "ForbiddenStyles" -> unwanted, "MetadataBeforeObject" ->
      TrueQ[metadataPosition < objectPosition], "Outputs" -> outputCount,
    "Graphics" -> graphicsCount, "DeadTutorialLinks" -> tutorialLinks,
    "Pass" -> TrueQ[missing === {} && unwanted === {} &&
      metadataPosition < objectPosition && outputCount >= 1 &&
      graphicsCount >= 1 && tutorialLinks === {}]|>
], {file, files}];

Scan[Print, results];
If[And @@ Lookup[results, "Pass"],
  Print["DOCUMENTATION STRUCTURE: PASS (", Length[results], " pages)"];
  Exit[0],
  Print["DOCUMENTATION STRUCTURE: FAIL"];
  Exit[1]];

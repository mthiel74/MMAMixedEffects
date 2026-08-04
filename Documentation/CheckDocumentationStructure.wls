documentationRoot = DirectoryName[ExpandFileName[$InputFileName]];
symbolDirectory = FileNameJoin[{documentationRoot, "English", "ReferencePages", "Symbols"}];
files = Sort@FileNames["*.nb", symbolDirectory];
required = {"History", "CategorizationSection", "KeywordsSection",
  "TemplatesSection", "ObjectName", "Usage", "Notes", "SeeAlsoSection",
  "TechNotesSection", "MoreAboutSection", "RelatedLinksSection",
  "ExamplesInitializationSection", "PrimaryExamplesSection",
  "ExtendedExamplesSection", "ExampleSection", "Input", "Output"};
forbidden = {"AnchorBarGrid", "ContextNameCell", "ObjectNameTranslation",
  "NotesSection", "HistorySection"};

results = Table[Module[{notebook, styles, graphicsCount, outputCount,
    metadataPosition, objectPosition, missing, unwanted},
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
  <|"File" -> FileNameTake[file], "MissingStyles" -> missing,
    "ForbiddenStyles" -> unwanted, "MetadataBeforeObject" ->
      TrueQ[metadataPosition < objectPosition], "Outputs" -> outputCount,
    "Graphics" -> graphicsCount,
    "Pass" -> TrueQ[missing === {} && unwanted === {} &&
      metadataPosition < objectPosition && outputCount >= 1 &&
      graphicsCount >= 1]|>
], {file, files}];

Scan[Print, results];
If[And @@ Lookup[results, "Pass"],
  Print["DOCUMENTATION STRUCTURE: PASS (", Length[results], " pages)"];
  Exit[0],
  Print["DOCUMENTATION STRUCTURE: FAIL"];
  Exit[1]];

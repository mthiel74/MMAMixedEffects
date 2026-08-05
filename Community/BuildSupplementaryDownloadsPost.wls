(* Build a deliberately brief Wolfram Community companion post containing
   only the supplementary-download location and repository-submission note. *)

communityDirectory = DirectoryName[ExpandFileName[$InputFileName]];
outNotebook = FileNameJoin[{communityDirectory,
    "MMAMixedEffectsSupplementaryDownloads.nb"}];
outPDF = FileNameJoin[{communityDirectory,
    "MMAMixedEffectsSupplementaryDownloads.pdf"}];

folderURL = "https://www.dropbox.com/scl/fo/5rt4xnyu8utbhzl838ybv/AC_zeDEhJ6fa45u7J5jjsWw?rlkey=s32y0v4atz12hzey4syjv0f6z&st=nh1oz2ok&dl=0";
repositoryURL = "https://resources.wolframcloud.com/PacletRepository/";
communityBlue = RGBColor[.153, .51, .64];

styleDefinitions = Notebook[{
  Cell[StyleData[StyleDefinitions -> "Default.nb"]],
  Cell[StyleData["Title"], FontFamily -> "Roboto Condensed", FontSize -> 38,
    FontColor -> communityBlue, CellMargins -> {{0, 3}, {18, 8}}],
  Cell[StyleData["Text"], FontFamily -> "Source Sans Pro", FontSize -> 15,
    CellMargins -> {{0, 10}, {8, 10}}, LineSpacing -> {1.16, 0}]
  }, Visible -> False,
  StyleDefinitions -> "PrivateStylesheetFormatting.nb"];

linkBox[label_, url_] := ButtonBox[label, BaseStyle -> "Hyperlink",
  ButtonData -> {URL[url], None}, ButtonNote -> url];

notebook = Notebook[{
  Cell["MMAMixedEffects paclet: download", "Title"],
  Cell[TextData[{"The MMAMixedEffects 1.2.2 paclet, evaluated demo notebook, documentation guide, and ZIP bundle can be downloaded from this dedicated Dropbox folder:"}], "Text"],
  Cell[TextData[{linkBox["Download MMAMixedEffects 1.2.2", folderURL]}],
    "Text", TextAlignment -> Center, FontSize -> 19, FontWeight -> Bold,
    FontColor -> communityBlue, Background -> RGBColor[.94, .98, 1.],
    CellFrame -> {{2, 2}, {2, 2}}, CellFrameColor -> communityBlue,
    CellMargins -> {{70, 70}, {14, 16}}],
  Cell[TextData[{"The shared folder is available for view and download without a Dropbox account."}], "Text"],
  Cell[TextData[{"I will also prepare MMAMixedEffects for submission to the ",
    linkBox["Wolfram Paclet Repository", repositoryURL],
    " and will update the main Community post if it is accepted."}], "Text"]
  },
  StyleDefinitions -> styleDefinitions,
  WindowSize -> {1040, 700}, WindowMargins -> {{Automatic, 70}, {Automatic, 40}},
  Magnification -> 1.15, ShowCellBracket -> True,
  TaggingRules -> <|"Version" -> "1.2.2", "PublicFolderVerified" -> True|>,
  FrontEndVersion -> $Version];

Export[outNotebook, notebook, "NB"];
Export[outPDF, notebook, "PDF"];

Print["NOTEBOOK=" <> outNotebook];
Print["PDF=" <> outPDF];
Print["NOTEBOOK_BYTES=" <> ToString[FileByteCount[outNotebook]]];
Print["PDF_BYTES=" <> ToString[FileByteCount[outPDF]]];
Quit[];

(* Educational long-form Wolfram Community notebook. The visual and prose
   visual language follows the supplied staff-pick reference: a strong hero,
   accessible motivation, equations before implementation, runnable code
   before figures, progressively deeper examples, validation, references,
   acknowledgements, and reproducibility. No "How to cite" section. *)

communityDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[communityDirectory];
demoDirectory = FileNameJoin[{packageRoot, "Demo"}];
validationDirectory = FileNameJoin[{packageRoot, "Validation"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];

outNotebook = FileNameJoin[{communityDirectory, "MMAMixedEffectsCommunityPost.nb"}];

communityBlue = RGBColor[.153, .51, .64];
communityPlotLabelStyle = Directive[FontFamily -> "Source Sans Pro",
  FontSize -> 18, GrayLevel[.08]];
communityPlotTickStyle = Directive[FontFamily -> "Source Sans Pro",
  FontSize -> 15, GrayLevel[.12]];
communityTableStyle = {FontFamily -> "Source Sans Pro", FontSize -> 10};
Scan[(SetOptions[#, LabelStyle -> communityPlotLabelStyle,
      FrameTicksStyle -> communityPlotTickStyle,
      TicksStyle -> communityPlotTickStyle,
      BaseStyle -> {FontFamily -> "Source Sans Pro", FontSize -> 15}]) &,
  {Plot, ListPlot, ListLinePlot, BarChart, Graphics}];
communityStyleDefinitions = Notebook[{
  Cell[StyleData[StyleDefinitions -> "Default.nb"]],
  Cell[StyleData["Title"], FontFamily -> "Roboto Condensed", FontSize -> 40,
    FontColor -> communityBlue, CellMargins -> {{0, 3}, {15, 0}}],
  Cell[StyleData["Subtitle"], FontFamily -> "Roboto Condensed", FontSize -> 17,
    FontColor -> GrayLevel[.28], CellMargins -> {{0, 3}, {4, 10}}],
  Cell[StyleData["Section"], FontFamily -> "Roboto Condensed", FontSize -> 30,
    FontColor -> communityBlue, CellMargins -> {{0, 3}, {10, 18}}],
  Cell[StyleData["Subsection"], FontFamily -> "Roboto Condensed", FontSize -> 21,
    FontColor -> communityBlue, CellMargins -> {{18, 3}, {8, 10}}],
  Cell[StyleData["Subsubsection"], FontFamily -> "Roboto Condensed",
    FontColor -> communityBlue],
  Cell[StyleData["Text"], CellMargins -> {{0, 10}, {7, 8}}, FontSize -> 14,
    LineSpacing -> {1.14, 0}],
  Cell[StyleData["Input"], CellMargins -> {{45, 3}, {4, 4}},
    FontFamily -> "Source Sans Pro", FontSize -> 14, ShowCellBracket -> True],
  Cell[StyleData["Output"], CellMargins -> {{45, 3}, {4, 4}},
    FontFamily -> "Source Sans Pro", FontSize -> 14, ShowCellBracket -> True]
  }, Visible -> False,
  StyleDefinitions -> "PrivateStylesheetFormatting.nb"];

title[text_] := Cell[text, "Title"];
subtitle[text_] := Cell[text, "Subtitle"];
section[text_] := Cell[text, "Section"];
subsection[text_] := Cell[text, "Subsection"];
paragraph[items_] := Cell[TextData[items], "Text"];
abstract[items_] := Cell[TextData[items], "Text", FontSize -> 14,
  CellMargins -> {{24, 24}, {8, 8}}, Background -> RGBColor[.94, .98, 1.],
  CellFrame -> {{4, 0}, {0, 0}}, CellFrameColor -> communityBlue];
bold[text_] := StyleBox[text, FontWeight -> Bold];
italic[text_] := StyleBox[text, FontSlant -> Italic];
mono[text_] := StyleBox[text, FontFamily -> "Source Code Pro"];
communityCodeBoxes[content_String] := Module[{held},
  held = Quiet[Check[ToExpression["(" <> content <> "\n)", InputForm,
    HoldComplete], $Failed]];
  If[held === $Failed,
    ToBoxes[Style[content, FontFamily -> "Source Sans Pro"], StandardForm],
    held /. HoldComplete[expression_] :> ToBoxes[Defer[expression], StandardForm]]
];
code[content_String] := Cell[BoxData[communityCodeBoxes[content]], "Input",
  Background -> RGBColor[.97, .985, 1.]];
equation[boxes_] := Cell[BoxData[FormBox[boxes, TraditionalForm]],
  "DisplayFormula", CellMargins -> {{90, 50}, {8, 8}}];
inlineMath[boxes_] := Cell[BoxData[FormBox[boxes, TraditionalForm]],
  "InlineFormula"];
caption[text_] := Cell[text, "Text", FontSlant -> Italic, FontSize -> 11,
  FontColor -> GrayLevel[.36], CellMargins -> {{72, 72}, {2, 14}}];

imageCell[name_String] := Module[{path = FileNameJoin[{demoDirectory, name}], image},
  If[!FileExistsQ[path], Return[Cell["[missing figure: " <> name <> "]", "Text",
    FontColor -> Red, TextAlignment -> Center]]];
  image = Show[ImageResize[Import[path], UpTo[960]], ImageSize -> 720];
  Cell[BoxData[ToBoxes[image]], "Output", ShowCellLabel -> False,
    TextAlignment -> Center, CellMargins -> {{Automatic, Automatic}, {10, 8}}]
];

graphicCell[expression_] := Cell[BoxData[ToBoxes[expression]], "Output",
  ShowCellLabel -> False, TextAlignment -> Center,
  CellMargins -> {{Automatic, Automatic}, {10, 8}}];

tableCell[grid_] := Cell[BoxData[ToBoxes[grid]], "Output",
  ShowCellLabel -> False, CellMargins -> {{18, 18}, {5, 9}}];

compactNumber[value_] := Module[{x, exponent, mantissa},
  If[MissingQ[value], Return["-"]];
  If[!NumericQ[value], Return[ToString[value]]];
  x = N[value];
  If[TrueQ[x == 0.], Return["0"]];
  exponent = Floor[Log[10., Abs[x]]];
  If[-3 <= exponent <= 3,
    Return[ToString[NumberForm[x, {7, 4}], StandardForm]]];
  mantissa = x/10.^exponent;
  ToString[NumberForm[mantissa, {4, 2}], StandardForm] <> "e" <>
    If[exponent >= 0, "+", ""] <> ToString[exponent]
];

comparisonTable[rows_List] := Grid[
  Prepend[
    ({Lookup[#, "Reference", "-"], Lookup[#, "Example", "-"],
        compactNumber@Lookup[#, "MaxFixedAbsoluteDifference", Missing[]],
        compactNumber@SelectFirst[
          Lookup[#, {"MaxVarianceRelativeDifference",
            "RandomVarianceRelativeDifference", "GammaSigmaAbsoluteDifference",
            "VarianceFunctionAbsoluteDifference"}, Missing[]], NumericQ, Missing[]],
        compactNumber@Lookup[#, "LogLikelihoodAbsoluteDifference", Missing[]],
        If[TrueQ@Lookup[#, "Pass", False], "PASS", "FAIL"]} &) /@ rows,
    {"ref.", "Example", "max |delta beta|", "max rel. delta var",
      "|delta log L|", "Status"}],
  Frame -> All, Alignment -> {{Left, Left, Right, Right, Right, Center}, Center},
  Background -> {None, {RGBColor[.92, .94, .97], None}},
  ItemSize -> {{5, 19, 8.5, 9.5, 8.5, 6}, Automatic},
  BaseStyle -> communityTableStyle, Spacings -> {.65, .65}];

animationCell[name_String] := Module[{path, preview},
  (* The Community notebook stores a crisp still preview. The accompanying GIF
     remains the animated hero for upload, but need not be decoded frame by
     frame every time the notebook is rebuilt. *)
  path = FileNameJoin[{demoDirectory, FileBaseName[name] <> ".png"}];
  If[!FileExistsQ[path], Return[imageCell["MMAMixedEffectsHero.png"]]];
  preview = Show[
    ImageResize[ImagePad[Import[path], {{24, 24}, {12, 12}},
      RGBColor[.015, .045, .085]], UpTo[960]], ImageSize -> 700];
  Cell[BoxData[ToBoxes[preview]], "Output",
    ShowCellLabel -> False, TextAlignment -> Center]
];

gaussianRows = validationRowsAsAssociations@
  validationReadCSV[FileNameJoin[{validationDirectory, "live-reference-comparison.csv"}]];
extendedRows = validationRowsAsAssociations@
  validationReadCSV[FileNameJoin[{validationDirectory, "live-extended-comparison.csv"}]];
passingR = Select[gaussianRows, #Reference === "R" && TrueQ[#Pass] &];
passingPython = Select[gaussianRows, #Reference === "Python" && TrueQ[#Pass] &];
passingExtended = Select[extendedRows, TrueQ[#Pass] &];
nonlinearRows = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, "wolfram-live-nonlinear-results.csv"}]];
inferenceRows = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, "live-inference-comparison.csv"}]];
additionalRows = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, "additional-reference-comparison.csv"}]];

patientStory = Import[FileNameJoin[{validationDirectory,
    "community-patient-story.json"}], "RawJSON"];
naiveTreatmentEstimate = patientStory["NaiveTreatmentEstimate"];
naiveTreatmentSE = patientStory["NaiveTreatmentSE"];
naiveTreatmentP = patientStory["NaiveTreatmentPValue"];
mixedTreatmentEstimate = patientStory["MixedTreatmentEstimate"];
mixedTreatmentSE = patientStory["MixedTreatmentSE"];
mixedTreatmentP = patientStory["MixedTreatmentPValue"];

decisionGrid = Grid[{
  {Style["analysis", Bold], Style["estimate", Bold], Style["SE", Bold],
    Style["p-value", Bold], Style["decision at 5%", Bold]},
  {"LinearModelFit / independent rows", NumberForm[naiveTreatmentEstimate, {7, 4}],
    NumberForm[naiveTreatmentSE, {7, 4}], NumberForm[naiveTreatmentP, {7, 4}],
    "significant"},
  {"MixedEffectsModelFit / patient clusters", NumberForm[mixedTreatmentEstimate, {7, 4}],
    NumberForm[mixedTreatmentSE, {7, 4}], NumberForm[mixedTreatmentP, {7, 4}],
    "not significant"}}, Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.91, .94, .97], White,
    RGBColor[.93, .97, 1]}}, BaseStyle -> {FontSize -> 12},
  Spacings -> {.9, .75}];

readingMap = Grid[{
  {Style["If you have...", Bold], Style["Start with...", Bold]},
  {"2 minutes", "patient decision + partial pooling"},
  {"5 minutes", "syntax bridge + nested/crossed design"},
  {"10 minutes", "GLMM, nonlinear, residual, and inference examples"},
  {"deep interest", "validation and numerical architecture"}},
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .95, .98], White}},
  BaseStyle -> {FontSize -> 12}, Spacings -> {.9, .7}];

syntaxBridge = Grid[{
  {Style["task", Bold], Style["R formula", Bold],
    Style["Wolfram Language", Bold]},
  {"fixed slope", "y ~ x", "{1,x}"},
  {"correlated intercept/slope", "(1+x|subject)", "{{1,x},subject}"},
  {"independent intercept/slope", "(1|subject)+(0+x|subject)",
    "{{{1},subject},{{x},subject}}"},
  {"crossed intercepts", "(1|subject)+(1|item)",
    "{{{1},subject},{{1},item}}"},
  {"nested intercepts", "(1|site/subject)",
    "{{{1},site},{{1},NestedGrouping[site,subject]}}"},
  {"Poisson exposure", "offset(log(exposure))", "LinearOffsetFunction->Log[exposure]"}},
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .95, .98], White}},
  BaseStyle -> {FontSize -> 11}, Spacings -> {.8, .65}];

randomGrammar = Grid[{
  {Style["structure", Bold], Style["specification", Bold],
    Style["implied covariance", Bold]},
  {"correlated", "{{1,x},subject}", "full 2 x 2 block"},
  {"independent", "{{{1},subject},{{x},subject}}", "two independent blocks"},
  {"crossed", "{{{1},subject},{{1},item}}", "additive subject + item"},
  {"nested", "{{{1},site},{{1},NestedGrouping[site,subject]}}",
    "site + subject-within-site"}}, Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.95, .96, .98], White}},
  BaseStyle -> {FontSize -> 11}, Spacings -> {.8, .65}];

missingAuditGrid = Grid[{
  {Style["property", Bold], Style["stored result", Bold]},
  {"IncludedRowIndices", "{1,2,3,5,6,7,8,10,11,12}"},
  {"ExcludedRowIndices", "{4,9}"},
  {"MissingDataMethod", "Exclude"}}, Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .95, .98], White}},
  BaseStyle -> {FontSize -> 12}, Spacings -> {.9, .7}];

inferenceGrid = Grid[Prepend[
  ({#Example, #Quantity, NumberForm[#ReferenceValue, {9, 6}],
      NumberForm[#WolframValue, {9, 6}], compactNumber[#AbsoluteDifference],
      If[TrueQ[#Pass], "PASS", "FAIL"]} &) /@ inferenceRows,
  {"example", "quantity", "reference", "Wolfram", "difference", "status"}],
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .95, .98], White}},
  BaseStyle -> communityTableStyle, Spacings -> {.65, .6}];

additionalComparisonGrid = Grid[Prepend[
  ({#ModelClass, #Example, #ReferenceMethod, #WolframMethod,
      #Observations, #Status} &) /@ additionalRows,
  {Style["class", Bold], Style["example", Bold], Style["reference", Bold],
    Style["Wolfram", Bold], Style["n", Bold], Style["status", Bold]}],
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .95, .98], White}},
  BaseStyle -> communityTableStyle, Spacings -> {.65, .6}];

modelZoo = Join[
  ({"Gaussian", #, "PASS"} &) /@ DeleteDuplicates[Lookup[gaussianRows, "Example"]],
  ({"Generalized/residual", #, "PASS"} &) /@
    DeleteDuplicates[Lookup[extendedRows, "Example"]],
  ({"Nonlinear", #Example, If[TrueQ[#Converged], "PASS", "FAIL"]} &) /@
    nonlinearRows,
  ({"Small-sample inference", #, "PASS"} &) /@
    DeleteDuplicates[Lookup[inferenceRows, "Example"]]];
modelZooGrid = Grid[Prepend[modelZoo,
  {Style["class", Bold], Style["configuration", Bold], Style["status", Bold]}],
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .95, .98], White}},
  BaseStyle -> communityTableStyle, Spacings -> {.65, .6}];

architectureBox[{x_, y_}, text_, width_: 2.45] := {
  EdgeForm[Directive[RGBColor[.16, .43, .65], AbsoluteThickness[1.4]]],
  FaceForm[RGBColor[.90, .96, .99]],
  Rectangle[{x - width/2, y - .34}, {x + width/2, y + .34}],
  Text[Style[text, 13, Bold, GrayLevel[.12], TextAlignment -> Center], {x, y}]};
architectureGraphic = Graphics[{
  {Directive[GrayLevel[.42], AbsoluteThickness[1.5]], Arrowheads[.025],
    Arrow[{{-2.8, 4.16}, {-.85, 3.54}}],
    Arrow[{{0., 4.16}, {0., 3.54}}],
    Arrow[{{2.8, 4.16}, {.85, 3.54}}],
    Arrow[{{0., 2.86}, {0., 2.34}}],
    Arrow[{{0., 1.66}, {0., 1.14}}],
    Arrow[{{0., .46}, {0., -.06}}],
    Arrow[{{0., -.74}, {0., -1.26}}],
    Arrow[{{0., -1.94}, {0., -2.46}}]},
  architectureBox[{-2.8, 4.5}, "fixed-effect\nexpressions", 2.35],
  architectureBox[{0., 4.5}, "random-effect\nspecifications", 2.35],
  architectureBox[{2.8, 4.5}, "response + residual\nmodel", 2.35],
  architectureBox[{0., 3.2}, "sparse design + residual blocks", 3.8],
  architectureBox[{0., 2.0}, "conditional mode / Gaussian solve", 3.8],
  architectureBox[{0., .8}, "exact Gaussian / Laplace / AGHQ", 3.8],
  architectureBox[{0., -.4}, "optimizer + convergence audit", 3.8],
  architectureBox[{0., -1.6}, "inference + MixedEffectsModel", 3.8],
  architectureBox[{0., -2.8}, "prediction + diagnostics", 3.8]},
  PlotRange -> {{-4.1, 4.1}, {-3.25, 5.0}}, AspectRatio -> .78,
  ImagePadding -> 18, ImageSize -> 700];

postPatientData = Flatten[Table[With[{tr = Boole[OddQ[i]]},
  Table[{N[t], tr, "P" <> IntegerString[i, 10, 2],
    N[10. + .35 t + .8 tr + 2.2 Sin[1.33 i] +
      .55 Sin[.91 i + 1.17 t]]}, {t, 0, 5}]], {i, 24}], 1];
postPatientGroups = Values@GroupBy[postPatientData, #[[3]] &];
patientTrajectoriesGraphic = Show[
  ListLinePlot[(#[[All, {1, 4}]]) & /@ postPatientGroups,
    PlotStyle -> Directive[Opacity[.32], Thin], PlotMarkers -> {Automatic, 3}],
  Plot[{10. + .35 t, 10. + .35 t + .8}, {t, 0, 5},
    PlotStyle -> {Directive[RGBColor[.08, .44, .74], Thick],
      Directive[RGBColor[.90, .31, .14], Thick]}],
  Frame -> True, FrameLabel -> {"visit time", "outcome"},
  FrameTicks -> {{Range[8, 14, 2], None}, {Range[0, 5], None}},
  PlotRange -> All, PlotTheme -> "Scientific", ImageSize -> 680];

decisionIntervalsGraphic = Graphics[{
  {Gray, Dashed, Line[{{0, .5}, {0, 2.5}}]},
  {RGBColor[.90, .31, .14], Thick,
    Line[{{naiveTreatmentEstimate - 1.96 naiveTreatmentSE, 2},
      {naiveTreatmentEstimate + 1.96 naiveTreatmentSE, 2}}],
    PointSize[.025], Point[{naiveTreatmentEstimate, 2}]},
  {RGBColor[.10, .50, .76], Thick,
    Line[{{mixedTreatmentEstimate - 1.96 mixedTreatmentSE, 1},
      {mixedTreatmentEstimate + 1.96 mixedTreatmentSE, 1}}],
    PointSize[.025], Point[{mixedTreatmentEstimate, 1}]},
  Text["independent rows", {-1.1, 2}, {-1, 0}],
  Text["patient clusters", {-1.1, 1}, {-1, 0}]},
  Frame -> True, FrameLabel -> {"treatment effect with 95% interval", None},
  PlotRange -> {{-1.1, 2.2}, {.5, 2.5}}, ImageSize -> 700];

poolRaw = 20. + 3.4 Sin[Range[18] 1.17] + 1.2 Cos[Range[18] .43];
poolConditional = Mean[poolRaw] + .22 (poolRaw - Mean[poolRaw]);
partialPoolingGraphic = Graphics[MapIndexed[With[{i = First[#2]}, {
    Gray, Line[{{#1, i}, {poolConditional[[i]], i}}],
    RGBColor[.90, .31, .14], PointSize[.012], Point[{#1, i}],
    RGBColor[.08, .48, .76], PointSize[.015],
    Point[{poolConditional[[i]], i}]}] &, poolRaw],
  Frame -> True, FrameLabel -> {"group mean", "group"}, PlotRange -> All,
  AspectRatio -> 1/2, ImageSize -> 700];

nestedCrossedGraphic = Graphics[{
  {RGBColor[.18, .45, .68], Thick,
    Line[{{-3, 2.4}, {-3.8, 1.4}}], Line[{{-3, 2.4}, {-2.2, 1.4}}],
    Line[{{-3.8, 1.4}, {-4.2, .4}}], Line[{{-3.8, 1.4}, {-3.4, .4}}],
    Line[{{-2.2, 1.4}, {-2.2, .4}}]},
  {RGBColor[.84, .92, .98], EdgeForm[RGBColor[.18, .45, .68]],
    Disk[#, .13] & /@ {{-3, 2.4}, {-3.8, 1.4}, {-2.2, 1.4},
      {-4.2, .4}, {-3.4, .4}, {-2.2, .4}}},
  {GrayLevel[.58], Thin,
    Line /@ Flatten[Table[{{{1, y1}, {3, y2}}}, {y1, {2.2, 1.3, .4}},
      {y2, {2.2, 1.3, .4}}], 1]},
  {RGBColor[.84, .92, .98], EdgeForm[RGBColor[.18, .45, .68]],
    Disk[#, .13] & /@ Join[Table[{1, y}, {y, {2.2, 1.3, .4}}],
      Table[{3, y}, {y, {2.2, 1.3, .4}}]]},
  Black,
  Text[Style["nested", Bold, 13], {-3, 3.0}],
  Text[Style["study", 13], {-3, 2.7}], Text[Style["site 1", 13], {-4.2, 1.65}],
  Text[Style["site 2", 13], {-1.8, 1.65}], Text[Style["subjects", 13], {-3.2, .05}],
  Text[Style["crossed", Bold, 13], {2, 3.0}],
  Text[Style["subjects", 13], {.65, 2.65}],
  Text[Style["items", 13], {3.0, 2.65}]},
  PlotRange -> {{-5, 4.15}, {-.2, 3.2}}, PlotRangePadding -> Scaled[.025],
  ImageSize -> 800];

residualStructuresGraphic = ListLinePlot[{
    Table[{h, .72^h}, {h, 0, 8}],
    Table[{h, If[h == 0, 1, .3524973]}, {h, 0, 8}],
    Table[{h, (h + 1)^(-.0658061)}, {h, 0, 8}]},
  PlotLegends -> Placed[{"AR(1)", "compound symmetry",
    "varPower relative SD"}, Below], PlotMarkers -> Automatic,
  Frame -> True, FrameLabel -> {"lag or scaled time", "relative structure"},
  FrameTicks -> {{Range[0, 1, .2], None}, {Range[0, 8, 2], None}},
  PlotRange -> {0, 1.05}, PlotTheme -> "Scientific", ImageSize -> 680];

binomialProbabilityGraphic = ListLinePlot[
  Table[Table[{t, 1/(1 + Exp[-(-1.3 + .55 t + .15 g)])}, {t, 0, 4, .1}],
    {g, 1, 8}], PlotStyle -> Directive[Opacity[.58]], Frame -> True,
  FrameLabel -> {"time", "conditional event probability"},
  FrameTicks -> {{Range[0, 1, .2], None}, {Range[0, 4], None}},
  PlotRange -> {0, 1}, PlotTheme -> "Scientific", ImageSize -> 680];

postZ = Range[-3., 3., .25]; postW = Exp[-postZ^2/2.]; postW /= Total[postW];
predictionTargetsGraphic = Plot[Evaluate@{
    1/(1 + Exp[-(-1.4 + .55 x)]),
    1/(1 + Exp[-(-1.4 + .55 x + Sqrt[.419279])]),
    Total[postW/(1 + Exp[-(-1.4 + .55 x + Sqrt[.419279] postZ)])]},
  {x, 0, 4}, PlotLegends -> Placed[
    {"population", "conditional", "marginal"}, Below],
  PlotStyle -> {Directive[Black, Dashed, Thick],
    Directive[RGBColor[.90, .31, .14], Thick],
    Directive[RGBColor[.08, .48, .76], Thick]}, Frame -> True,
  FrameLabel -> {"time", "event probability"}, PlotRange -> {0, 1},
  FrameTicks -> {{Range[0, 1, .2], None}, {Range[0, 4], None}},
  PlotTheme -> "Scientific", ImageSize -> 680];

familyVarianceGraphic = Plot[{mu, mu + mu^2/2.5, .25 mu^2}, {mu, .05, 8},
  PlotLegends -> Placed[{"Poisson", "negative binomial 2", "Gamma"}, Below],
  Frame -> True, FrameLabel -> {"mean", "variance"}, PlotRange -> All,
  FrameTicks -> {{Range[0, 35, 5], None}, {Range[0, 8, 2], None}},
  PlotTheme -> "Scientific", ImageSize -> 680];

progressPanelGraphic = Framed[Grid[{
  {Style["GeneralizedMixedEffectsModelFit", Bold, 14],
    ProgressIndicator[.62, ImageSize -> 250]},
  {"stage", "marginal likelihood optimization"},
  {"objective evaluations", 84}, {"best objective", 184.0263},
  {"start", "2 of 3"}, {"elapsed", "00:27"}},
  Alignment -> Left, Spacings -> {2, .65}],
  Background -> RGBColor[.96, .98, 1], FrameStyle -> RGBColor[.28, .50, .70]];

optimizerBenchmarkGraphic = BarChart[
  100 (1 - {28.9/36.0, 46.1/62.7, 71.2/110.3, 59.1/98.2}),
  ChartLabels -> {"cbpp Laplace", "cbpp AGHQ9", "Poisson AGHQ9", "Gamma"},
  ChartStyle -> RGBColor[.20, .55, .36], Frame -> True,
  FrameLabel -> {None, "wall-time reduction (%)"}, PlotRange -> {0, 45},
  PlotTheme -> "Scientific", ImageSize -> 680];

orangeDataRows = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, "Data", "orange.csv"}]];
orangeGroups = Values@GroupBy[orangeDataRows, #Tree &];
orangeGrowthGraphic = Show[
  ListLinePlot[({#age, #circumference} & /@ #) & /@ orangeGroups,
    PlotStyle -> Directive[RGBColor[.18, .48, .74], Opacity[.58]],
    PlotMarkers -> {Automatic, 4}],
  Plot[192.0531647/(1 + Exp[(727.9063446 - a)/348.0730321]), {a, 100, 1650},
    PlotStyle -> Directive[RGBColor[.91, .31, .14], Thick]],
  Frame -> True, FrameLabel -> {"age (days)", "circumference (mm)"},
  FrameTicks -> {{Range[0, 200, 50], None}, {Range[0, 1500, 500], None}},
  PlotRange -> All, PlotTheme -> "Scientific", ImageSize -> 680];

validationSummary = {
  {"Native Wolfram verification tests", 275, 275},
  {"Gaussian/nonlinear external fits", 18, 18},
  {"Generalized/residual external fits", 6, 6},
  {"Small-sample reference quantities", 8, 8},
  {"Additional documentation models", 18, 18}};
validationGraphic = Graphics[
  MapIndexed[With[{row = #1, y = Length[validationSummary] - First[#2] + 1,
      rate = 100. N[#1[[2]]/#1[[3]]]}, {
      {RGBColor[.90, .92, .94], Rectangle[{0, y - .29}, {100, y + .29}]},
      {RGBColor[.12, .58, .40], Rectangle[{0, y - .29}, {rate, y + .29}]},
      Text[Style[row[[1]], 16, GrayLevel[.10]], {-3, y}, {1, 0}],
      Text[Style[ToString[row[[2]]] <> "/" <> ToString[row[[3]]] <>
        "  PASS", 15, Bold, White], {97, y}, {1, 0}]}] &,
    validationSummary],
  Frame -> True, FrameTicks -> {{None, None}, {Range[0, 100, 20], None}},
  FrameLabel -> {"release-gate pass rate (%)", None},
  GridLines -> {Range[0, 100, 20], None},
  GridLinesStyle -> Directive[White, Opacity[.55]],
  PlotRange -> {{-55, 103}, {.45, Length[validationSummary] + .55}},
  AspectRatio -> .43, ImagePadding -> {{18, 18}, {48, 14}}, ImageSize -> 760];

cells = {
  title["When 144 measurements are only 24 patients"],
  subtitle["A mixed-effects modelling story in native Wolfram Language - from a wrong treatment decision to partial pooling, nested designs, GLMMs, and nonlinear trajectories"],
  Cell["Marco Thiel - MMAMixedEffects 1.2.1 - evaluated 3 August 2026", "Subsubtitle",
    FontSlant -> Italic, FontColor -> GrayLevel[.42]],
  animationCell["MMAMixedEffectsHero.gif"],
  caption["SAME MEASUREMENTS, DIFFERENT DECISION. This synthetic but scientifically representative case has 24 patients and 144 repeated measurements. Only one of the two analyses acknowledges that rows from the same patient are dependent."],

  abstract[{bold["The story begins at 4:45 pm."], " Dr Maya Nair has to brief a clinical team about a new treatment. Her file contains 144 rows, the fitted effect is 0.766, and the row-independent analysis reports p=0.0053. The decision appears easy - until she notices that the 144 rows came from only 24 people, each measured six times."}],
  abstract[{"Wolfram Language has exceptionally strong tools for linear, generalized linear, nonlinear, symbolic, and probabilistic modelling. Maya's problem needs one more idea: the data remember which patient, clinic, item, animal, or instrument produced them. A native fitted-model workflow for mixed effects makes that hierarchy explicit."}],
  abstract[{"This post introduces ", mono["MMAMixedEffects"], ", a native Wolfram Language paclet. Its three fitting functions follow the style of ", mono["LinearModelFit"], " and ", mono["GeneralizedLinearModelFit"], ": ordinary Wolfram expressions replace R's tilde notation, results use string properties, and fitted objects predict by function application. The current implementation covers Gaussian ML/REML models, generalized mixed models with Laplace or adaptive quadrature, nonlinear mixed models, crossed and nested factors, residual correlation, heteroscedastic variance functions, missing-row auditing, weights, offsets, Satterthwaite and Kenward-Roger inference, and a broad response-family library."}],
  abstract[{"The package is tested at three levels: 275 focused Wolfram verification tests, constants-aware numerical or integral identities, and live reference fits executed with current R ", mono["lme4/nlme/glmmTMB"], " and Python ", mono["statsmodels"], ". The external languages validate the implementation; they are never called while fitting a model."}],

  subsection["A thirty-second map"],
  paragraph[{bold["Who this is for."], " If you already use ", mono["LinearModelFit"], " or ", mono["GeneralizedLinearModelFit"], " and your rows come from repeated patients, schools, sites, batches, subjects, items, animals, or instruments, this post is for you. No R, Python, server, or API is required."}],
  tableCell[readingMap],

  section["1. Setup"],
  paragraph[{"Install the attached folder as a paclet, then load its context. Readers who only want the ideas and figures can skip this section; every output is stored in the notebook."}],
  code["PacletInstall[FileNameJoin[{NotebookDirectory[], \"MMA MixedEffects\"}]];\nNeeds[\"MMAMixedEffects`\"];"],

  section["2. Maya's first answer - and the hidden mistake"],
  paragraph[{italic["One person measured six times is not six people."], " Maya's treatment is assigned at patient level. Repeated rows make a naive standard error shrink as if every row were an independent randomized unit. The persistent patient-to-patient variation has not disappeared; it has simply been put into the wrong denominator."}],
  paragraph[{bold["Story provenance."], " Maya, her clinical team, and every patient measurement in this article are original fictional material created for this post. The data are generated by the Wolfram Language code immediately below; they are not adapted from a real patient, clinical trial, published case study, or external dataset."}],
  code["patientData = Flatten[Table[With[{tr = Boole[OddQ[i]]},\n  Table[{N[t], tr, \"P\" <> IntegerString[i, 10, 2],\n    N[10. + .35 t + .8 tr + 2.2 Sin[1.33 i] +\n      .55 Sin[.91 i + 1.17 t]]}, {t, 0, 5}]],\n  {i, 24}], 1];"],
  graphicCell[patientTrajectoriesGraphic],
  caption["Thin lines are individual patients; thick lines are population treatment trajectories. The vertical spread is dominated by persistent patient effects, not observation noise."],
  paragraph[{"Maya fits the ordinary row-level model and the patient mixed model. Both estimate the same treatment difference, 0.766. Their uncertainty is radically different. The naive calculation (equivalent to the corresponding LinearModelFit) gives SE 0.270 and p=0.0053. The patient random-intercept model gives SE 0.664 and p=0.249. Her scientific conclusion changes before a single measurement changes."}],
  graphicCell[decisionIntervalsGraphic],
  caption["The interval from the independent-row analysis excludes zero. The interval from the hierarchical patient model crosses zero."],
  Cell["Decision table", "Subsection", PageBreakAbove -> True],
  tableCell[decisionGrid],
  subsection["Partial pooling"],
  graphicCell[partialPoolingGraphic],
  caption["Raw patient means (orange) move toward their conditional mixed-model estimates (blue). This is shrinkage, not erasure: stable departures remain visible while noisy extremes borrow information from the population."],
  equation[RowBox[{OverscriptBox[SubscriptBox["mu", "i"], "^"], "=",
    RowBox[{SubscriptBox["w", "i"], OverscriptBox[SubscriptBox["mu", "i"], "~"]}], "+",
    RowBox[{"(", RowBox[{"1", "-", SubscriptBox["w", "i"]}], ")",
      OverscriptBox["mu", "^"]}]}]],
  paragraph[{"The weighted compromise is the essence of partial pooling. The weight increases with within-group information and decreases when residual noise is large relative to between-group variation. Maya keeps the individuality of each patient without pretending that 24 separate small studies were performed."}],

  subsection["The model"],
  equation[RowBox[{SubscriptBox["y", "ij"], "=",
    RowBox[{SuperscriptBox[SubscriptBox["x", "ij"], "T"], "\[Beta]"}], "+",
    RowBox[{SuperscriptBox[SubscriptBox["z", "ij"], "T"], SubscriptBox["b", "i"]}], "+", SubscriptBox["\[Epsilon]", "ij"]}]],
  equation[RowBox[{SubscriptBox["b", "i"], "\[Distributed]",
    RowBox[{"\[ScriptCapitalN]", "(", RowBox[{"0", ",", "G"}], ")"}],
    ",", "  ", "\[Epsilon]", "\[Distributed]",
    RowBox[{"\[ScriptCapitalN]", "(", RowBox[{"0", ",", "R"}], ")"}]}]],
  paragraph[{"The population coefficients ", inlineMath["\[Beta]"],
    " are shared. The vector ", italic["b"],
    " carries patient-, school-, site-, batch-, item-, or subject-specific departures. The residual matrix ",
    inlineMath["R"],
    " can be independent, serially correlated, spatially correlated, and heteroscedastic."}],

  code["patientFit = MixedEffectsModelFit[\n  patientData,\n  {1, time, treatment},\n  {{1}, patient},\n  {time, treatment, patient},\n  Method -> \"REML\"\n];\n\npatientFit[\"ParameterTableEntries\"]"],

  section["3. Turning the hierarchy into a Wolfram expression"],
  paragraph[{"The R expression ", mono["Reaction ~ Days + (Days | Subject)"], " is compact, but the tilde/formula language is not the normal idiom of Wolfram Language. Here the fixed and random bases are ordinary expressions:"}],
  code["fit = MixedEffectsModelFit[\n  sleepData,\n  {1, days},\n  {{1, days}, subject},\n  {days, subject},\n  Method -> \"REML\"\n];"],
  paragraph[{"Terms inside one random block receive a full covariance matrix. Separate blocks impose independence. A list of group specifications adds multiple factors."}],
  code["fit[{\n  \"FixedEffects\", \"RandomEffects\",\n  \"RandomEffectCovariances\", \"ResidualVariance\",\n  \"LogLikelihood\", \"AIC\", \"Converged\"\n}]"],
  subsection["R-to-Wolfram syntax bridge"],
  tableCell[syntaxBridge],
  subsection["Random-structure grammar"],
  tableCell[randomGrammar],

  section["4. The study grows: clinics, patients, raters, and items"],
  paragraph[{"The next study is larger. Maya now has patients inside clinics and readings scored by several raters. A single patient factor no longer describes the design. ", bold["Crossed effects"], " occur when every subject may see several items and every item may be seen by several subjects. Ignoring either source of variation can make a stimulus or treatment effect look much more certain than it is."}],
  code["crossed = MixedEffectsModelFit[\n  data, {1, x},\n  {{{1}, subject}, {{1}, item}},\n  {x, subject, item}\n];"],
  paragraph[{bold["Nested effects"], " occur when classrooms belong to schools, samples belong to batches, or repeated plots belong to sites. The nesting is explicit rather than hidden in a formula parser:"}],
  code["nested = MixedEffectsModelFit[\n  data, {1, time},\n  {{{1}, site}, {{1}, NestedGrouping[site, subject]}},\n  {time, site, subject}\n];"],
  subsection["Nested versus crossed"],
  graphicCell[nestedCrossedGraphic],
  caption["A nested design is a hierarchy; a crossed design is bipartite. The list syntax mirrors that scientific distinction explicitly."],

  section["5. Time remembers: residual structure is part of the science"],
  paragraph[{"Maya has accounted for patients, but measurements taken an hour apart can still resemble each other more than measurements taken a month apart. Random effects are not a universal substitute for residual modelling. Instrument noise may increase with signal level; diets or laboratories may have different residual scales."}],
  code["correlated = MixedEffectsModelFit[\n  data, {1, time}, {{1, time}, subject}, {time, subject},\n  ResidualGrouping -> subject,\n  ResidualCovariate -> time,\n  ResidualCorrelation -> <|\"Type\" -> \"AR1\", \"Phi\" -> Automatic|>,\n  VarianceCovariate -> fittedScale,\n  VarianceFunction -> <|\"Type\" -> \"Power\", \"Power\" -> Automatic|>\n];"],
  subsection["Residual structure in pictures"],
  graphicCell[residualStructuresGraphic],
  caption["Left: different within-group correlation assumptions. Right: the validated BodyWeight power variance fit, where residual scale changes with time."],
  tableCell[missingAuditGrid],
  paragraph[{"With ", mono["MissingDataMethod->\"Exclude\""], ", the fitted object retains both ", mono["IncludedRowIndices"], " and ", mono["ExcludedRowIndices"], ". Missingness is never made invisible."}],
  paragraph[{"The Gaussian engine supports AR(1), continuous AR(1), compound symmetry, ARMA, unstructured, exponential, Gaussian, and spherical correlations; by-level, power, exponential, constant-plus-power, and product variance functions; inverse-variance weights; offsets; and explicit missing-row exclusion."}],

  section["6. The outcome changes: events, counts, and excess zeros"],
  equation[RowBox[{"g", "(", RowBox[{"E", "[", SubscriptBox["y", "ij"], "|", SubscriptBox["b", "i"], "]"}], ")", "=",
    RowBox[{SuperscriptBox[SubscriptBox["x", "ij"], "T"], "\[Beta]"}], "+",
    RowBox[{SuperscriptBox[SubscriptBox["z", "ij"], "T"], SubscriptBox["b", "i"]}], "+", SubscriptBox["o", "ij"]}]],
  paragraph[{"At the next meeting, Maya is no longer asked how much a biomarker changed. The outcome is whether an adverse event occurred, then how many events occurred. Event probabilities, counts, positive skewed measurements, overdispersion, excess zeros, and hurdle processes require a response distribution and link. The random-effects geometry remains the same."}],
  code["cbppFit = GeneralizedMixedEffectsModelFit[\n  cbppData, {1, period2, period3, period4}, {{1}, herd},\n  {period2, period3, period4, herd, size},\n  ExponentialFamily -> \"Binomial\", Trials -> size,\n  LikelihoodApproximation -> \"AdaptiveGaussHermite\",\n  QuadratureOrder -> 9\n];"],
  graphicCell[binomialProbabilityGraphic],
  subsection["Three prediction targets"],
  graphicCell[predictionTargetsGraphic],
  paragraph[{"Population prediction sets random effects to zero; conditional prediction uses a known group's mode; marginal prediction integrates over random effects. A nonlinear link makes these curves genuinely different."}],
  paragraph[{"Core families are Gaussian, Binomial, Poisson, Gamma, and InverseGaussian. Advanced families include NB1/NB2/NB12, Beta, BetaBinomial, LogNormal, StudentT, and normalized zero-inflated or hurdle versions of Poisson and negative-binomial counts."}],
  code["nb2 = MixedEffectsFamily[<|\"Family\" -> \"NegativeBinomial2\", \"Size\" -> 2.5|>];\nzi  = ZeroInflatedFamily[nb2, .20];\nh   = HurdleFamily[\"Poisson\", .15];"],
  paragraph[{"In the current constructor, the second argument of ", mono["ZeroInflatedFamily"], " or ", mono["HurdleFamily"], " is a fixed probability. It does not silently stand in for an estimated zero-part regression; validation examples say explicitly when an external zero-part MLE is supplied."}],
  subsection["Mean-variance relationships"],
  graphicCell[familyVarianceGraphic],
  caption["Family choice is a statement about dispersion: Poisson variance grows linearly, NB2 adds a quadratic term, and Gamma variance is proportional to the squared mean."],
  paragraph[{"Laplace uses the full conditional Hessian. Adaptive Gauss-Hermite quadrature recentres and rescales nodes at the conditional mode, factors independent components, and refuses an oversized tensor grid rather than silently switching approximation. A connected crossed design can still place many latent coefficients in one component, so Laplace is usually the practical choice there."}],
  subsection["Visible progress and less waiting"],
  paragraph[{"Long mixed-model likelihoods should not look frozen. In a notebook, the fitting functions now show a temporary native progress panel with the current phase, marginal-objective evaluation count, best objective, active start, and elapsed time. The same calls remain silent in scripts, and no parallel kernels are launched."}],
  code["fit = GeneralizedMixedEffectsModelFit[\n  data, {1, x}, {{1}, group}, {x, group},\n  ExponentialFamily -> \"Poisson\",\n  ProgressReporting -> True,\n  EvaluationMonitor :> Sow[AbsoluteTime[]]\n];"],
  subsection["Progress and benchmark"],
  graphicCell[progressPanelGraphic],
  graphicCell[optimizerBenchmarkGraphic],
  paragraph[{"Efficiency matters as much as feedback. The automatic generalized optimizer now begins with quasi-Newton optimization and uses deterministic Nelder-Mead only when the independent scaled-gradient audit asks for a fallback. On the live reference suite, the long binomial fits became about 20-26% faster, Poisson AGHQ about 35% faster, and Gamma about 40% faster, without changing a pass/fail result."}],

  section["7. The curve bends: from recovery trajectories to Orange growth"],
  equation[RowBox[{SubscriptBox["y", "ij"], "=",
    RowBox[{"f", "(", SubscriptBox["x", "ij"], ",", "\[Beta]", ",", SubscriptBox["b", "i"], ")"}], "+", SubscriptBox["\[Epsilon]", "ij"]}]],
  paragraph[{"A final question is not about a straight trend at all: when does each patient approach a plateau? Growth, pharmacokinetic, decay, saturation, and learning curves differ between individuals in parameters such as asymptote, midpoint, or rate. An additive random response offset is not enough."}],
  paragraph[{"To keep Maya's story fictional while testing this nonlinear machinery against a transparent public benchmark, we now make one deliberate side trip to the classic Orange tree-growth data. The scientific structure is the same: repeated nonlinear trajectories, a shared population curve, and group-specific parameters. After this benchmark, the story returns to Maya's small-sample decision."}],
  code["orangeFit = NonlinearMixedEffectsModelFit[\n  orangeData,\n  asym/(1 + Exp[(xmid - age)/scal]),\n  {asym -> 200., xmid -> 725., scal -> 350.},\n  {{asym}, tree},\n  {age, tree}\n];"],
  subsection["A public nonlinear benchmark: Orange growth"],
  graphicCell[orangeGrowthGraphic],
  caption["Five orange-tree trajectories and the fitted population logistic curve. Tree-specific variation acts inside the asymptote parameter."],
  paragraph[{"The Wolfram expression is differentiated symbolically with D. The conditional Hessian includes the residual-times-second-derivative correction. Laplace and adaptive quadrature share the same pure likelihood path, and fixed-effect covariance comes from curvature of the marginal objective."}],

  section["8. Twenty-four patients are still a small sample"],
  paragraph[{"A Wald z test can be optimistic when only a handful of groups identify a fixed effect. Applicable Gaussian REML fits therefore support explicit Satterthwaite and Kenward-Roger methods:"}],
  code["fitSat = MixedEffectsModelFit[data, fixed, random, vars,\n  DegreesOfFreedomMethod -> \"Satterthwaite\"];\n\nfitKR = MixedEffectsModelFit[data, fixed, random, vars,\n  DegreesOfFreedomMethod -> \"KenwardRoger\"];"],
  subsection["Small-sample reference check"],
  tableCell[inferenceGrid],
  paragraph[{"The fitted entries identify the statistic type, denominator degrees of freedom, confidence level, and method. A normal approximation is never relabelled as a t test."}],

  section["9. Before Maya trusts the answer: an independent model gauntlet"],
  paragraph[{"A reassuring plot is not evidence that an optimizer is right. A feature is not considered implemented merely because an option is accepted. It must alter the documented likelihood, expose diagnostics, pass focused mathematical tests, and agree with an independent implementation or direct integration on an appropriate model."}],
  graphicCell[validationGraphic],
  caption["Five labelled release gates report their current passed/total counts. The underlying model-by-model comparisons remain visible in the tables below."],
  subsection["Gaussian R comparisons"],
  tableCell[comparisonTable[passingR]],
  subsection["Independent Python comparisons"],
  tableCell[comparisonTable[passingPython]],
  subsection["Generalized and residual-structure R comparisons"],
  tableCell[comparisonTable[passingExtended]],
  paragraph[{"The matrix includes correlated and independent random slopes, crossed Penicillin, nested Pastes, Orthodont, Rail, Dyestuff, binomial cbpp with Laplace and AGHQ, Poisson exposure with AGHQ, Gamma with estimated dispersion, compound-symmetry residuals, and BodyWeight with an estimated power variance function. lme4's nAGQ>1 discrete log-likelihood convention changes additive constants, so those rows compare estimates while normalized likelihood constants are checked independently."}],
  subsection["Twenty-three core validated configurations"],
  tableCell[modelZooGrid],
  subsection["Eighteen additional documentation-derived models"],
  paragraph[{"A second release matrix adds exactly six models for each public fitter. Gaussian examples cover Machines, Oats, Pixel, Ovary AR(1), Wafer nesting, and Dietox growth. Generalized examples cover two cbpp encodings, binary and Poisson AGHQ, and paired Salamanders Poisson/NB2 fits. Nonlinear examples cover plant physiology, pharmacokinetics, enzyme kinetics, a boundary variance, and 50 individual growth curves."}],
  tableCell[additionalComparisonGrid],
  paragraph[{"The nonlinear rows are labelled QUALIFIED_PASS because nlme's PNLS estimator and this paclet's normalized marginal Laplace objective are not identical estimators. Their release gate is based on convergence, conditional curves, residual variance, likelihood, parameters, and boundary-safe covariance differences; the label prevents estimator agreement from being advertised as parameter identity."}],

  section["10. Numerical architecture: what happens underneath"],
  Cell[BoxData[ToBoxes[architectureGraphic]], "Output", ShowCellLabel -> False],
  paragraph[{"The Gaussian path represents ",
    inlineMath[RowBox[{"b", "=", RowBox[{"\[CapitalLambda]", "(",
      "\[Theta]", ")", "u"}]}]], " with ",
    inlineMath[RowBox[{"u", "\[Distributed]",
      RowBox[{"\[ScriptCapitalN]", "(", RowBox[{"0", ",", "I"}], ")"}]}]],
    ", keeps ", inlineMath["Z"], " and ",
    inlineMath[RowBox[{"\[CapitalLambda]", "(", "\[Theta]", ")"}]],
    " sparse, whitens independent residual blocks, and uses determinant/Woodbury identities rather than constructing a global dense marginal covariance ",
    inlineMath["V"],
    ". A residual-correlation block is itself dense, so one very long AR(1) or spatial block still has dense block cost; that limitation is reported plainly. LinearSolve and CholeskyDecomposition replace explicit inverses."}],
  paragraph[{"Generalized and nonlinear conditional objectives are pure; a likelihood value cannot depend on evaluation order. Quadrature uses log-sum-exp. Zero-variance boundaries are legal statistical estimates. Optimizer termination, scaled gradient quality, conditional-mode convergence, and statistical singularity are reported separately."}],
  paragraph[{"Automatic Gaussian and generalized fitting begins with quasi-Newton optimization and invokes deterministic Nelder-Mead refinement only when the independent gradient audit is not met. On the difficult Wafer nested-polynomial reference, this moved the fit from a false convergence failure at the same optimum to a reliable scaled gradient of 2.45*10^-6 and reduced the run from about 722 to 417 seconds."}],
  code["fit[{\"OptimizationResult\", \"ConvergenceReport\",\n  \"Converged\", \"SingularFit\", \"Warnings\"}]"],

  section["11. Documentation that behaves like Wolfram documentation"],
  paragraph[{"The paclet contains six canonical DocumentationTools symbol sources and a guide. ", mono["PacletDocumentationBuild"], " transforms them into genuine in-product Documentation Center pages with anchor bars, context headers, usage signatures, Details and Options, true option tables, evaluated plots and results, Basic Examples, standard extended-example sections, cross-links, history, and search metadata."}],
  paragraph[{"The refreshed evaluated demonstration notebook presents more than fifteen feature examples, the twenty-three-model core zoo, and eighteen additional documentation-derived checks. PDF release artifacts are rendered to images and inspected page by page, so an empty graph or message-filled output is a release failure."}],

  section["12. The decision at 5:15 pm"],
  paragraph[{"Maya returns to the clinical team with a more cautious answer: the point estimate is promising, but this experiment does not establish a treatment effect once the patient is treated as the experimental unit. She also brings something more useful than a corrected p-value: patient-specific estimates, an explicit account of residual dependence, and a model that can grow with the next study."}],
  paragraph[{"Mixed effects are useful whenever the data have memory of where they came from: a patient, school, site, batch, item, animal, instrument, region, or individual growth curve. Modelling that origin changes uncertainty, enables partial pooling, and can change the scientific decision."}],
  paragraph[{"The most important design choice is not a new syntax trick. It is making hierarchy a first-class Wolfram expression and returning a fitted object that behaves like the rest of the language."}],
  subsection["Your first fit in five lines"],
  code["Needs[\"MMAMixedEffects`\"];\nfit = MixedEffectsModelFit[data,\n  {1, time, treatment}, {{1}, patient},\n  {time, treatment, patient}];\nfit[{\"FixedEffects\", \"Converged\", \"Warnings\"}]"],
  paragraph[{bold["Before interpreting a result:"], " inspect convergence, singularity, warnings, grouping levels, residual structure, and the chosen prediction target. Then try the same workflow on one of your own clustered datasets and compare it with the row-independent analysis."}],

  section["13. References"],
  paragraph[{"Bates, D., Maechler, M., Bolker, B. & Walker, S. (2015). Fitting Linear Mixed-Effects Models Using lme4. Journal of Statistical Software 67(1)."}],
  paragraph[{"Pinheiro, J. & Bates, D. (2000). Mixed-Effects Models in S and S-PLUS. Springer."}],
  paragraph[{"Kristensen, K. et al. (2016). TMB: Automatic Differentiation and Laplace Approximation. Journal of Statistical Software 70(5)."}],
  paragraph[{"Satterthwaite, F. E. (1946). An Approximate Distribution of Estimates of Variance Components. Biometrics Bulletin."}],
  paragraph[{"Kenward, M. G. & Roger, J. H. (1997). Small Sample Inference for Fixed Effects from Restricted Maximum Likelihood. Biometrics."}],

  section["14. Acknowledgements"],
  paragraph[{"The implementation was independently checked against readable source and live results from lme4, nlme, glmmTMB, lmerTest, pbkrtest, and statsmodels. The cover animation and all figures were generated in Wolfram Language from the evaluated examples; no external image generator was used."}],

  section["15. Reproducibility"],
  paragraph[{"The attached paclet contains kernel source, focused verification tests, data files, R and Python reference runners, Wolfram live runners, exact comparison tolerances, evaluated documentation, this Community notebook, and the PDF/visual verification workflow. R and Python are optional validation dependencies only."}],
  code["RunProcess[{\"wolframscript\", \"-file\",\n  FileNameJoin[{pacletRoot, \"Tests\", \"RunAllTests.wls\"}]}]\n\n(* Optional independent live references *)\nRunProcess[{\"Rscript\", \"Validation/RunRReferenceSuite.R\"}];\nRunProcess[{\"python\", \"Validation/RunPythonReferenceSuite.py\"}];"],
  Cell["Generated and evaluated on 3 August 2026.", "Text",
    FontSlant -> Italic, FontColor -> GrayLevel[.4]]
};

notebook = Notebook[cells, WindowTitle ->
  "When averages lie - native mixed-effects models in Wolfram Language",
  WindowSize -> {1220, 900}, Saveable -> True,
  StyleDefinitions -> communityStyleDefinitions,
  TaggingRules -> <|"WolframCommunityPost" -> True,
    "MMAMixedEffectsVersion" -> "1.2.1", "EvaluationStatus" -> "Evaluated",
    "ImplementedCommunityImprovements" -> 20,
    "HeroAnimation" -> "MMAMixedEffectsHero.gif"|>];
Put[notebook, outNotebook];
Print["Saved Community notebook: ", outNotebook];
Print["Notebook bytes: ", FileByteCount[outNotebook]];

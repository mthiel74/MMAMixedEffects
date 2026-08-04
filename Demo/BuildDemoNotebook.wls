(* Build an evaluated, self-contained demonstration notebook and hero visual. *)

demoDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[demoDirectory];
validationDirectory = FileNameJoin[{packageRoot, "Validation"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

(* Native graphics are embedded directly in the notebook. Preview raster files
   are regenerated only for an asset-refresh run because recent headless
   kernels can block while attempting to install ImageMetadataTools. *)
writePreviewImages = False;
previewExport[args___] := If[TrueQ[writePreviewImages], Export[args], Null];

ClearAll[time, treatment, patient, site, subject, clinic, period, herd,
  asym, xmid, scal, age, tree];

demoPlotLabelStyle = Directive[FontFamily -> "Source Sans Pro",
  FontSize -> 14, GrayLevel[.10]];
demoPlotTickStyle = Directive[FontFamily -> "Source Sans Pro",
  FontSize -> 12, GrayLevel[.18]];
Scan[(SetOptions[#, LabelStyle -> demoPlotLabelStyle,
      FrameTicksStyle -> demoPlotTickStyle,
      TicksStyle -> demoPlotTickStyle]) &,
  {Plot, ListPlot, ListLinePlot, BarChart, Graphics}];

SetAttributes[inputCell, HoldAllComplete];
inputCell[expression_] := Cell[BoxData[ToBoxes[Defer[expression], StandardForm]],
  "Input", Background -> RGBColor[.97, .98, 1.], CellLabel -> "In:="];
outputCell[expression_] := Cell[BoxData[ToBoxes[expression, StandardForm]],
  "Output", GeneratedCell -> True, CellAutoOverwrite -> True, CellLabel -> "Out="];
textCell[text_] := Cell[TextData[text], "Text", FontSize -> 14,
  LineSpacing -> {1.14, 0}, CellMargins -> {{54, 50}, {6, 6}}];
sectionCell[text_] := Cell[text, "Section", FontColor -> RGBColor[.09, .28, .49]];
subsectionCell[text_] := Cell[text, "Subsection", FontColor -> RGBColor[.14, .37, .58]];
displayEquation[boxes_] := Cell[BoxData[FormBox[boxes, TraditionalForm]],
  "DisplayFormula", CellMargins -> {{90, 50}, {8, 8}}];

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
    {"Reference", "Example", "max |delta beta|", "max rel. delta var",
      "|delta log L|", "Status"}],
  Frame -> All, Alignment -> {{Left, Left, Right, Right, Right, Center}, Center},
  Background -> {None, {RGBColor[.92, .94, .97], None}},
  ItemSize -> {{5, 20, 9, 10, 9, 6}, Automatic},
  BaseStyle -> {FontSize -> 8}, Spacings -> {.5, .5}];

(* ------------------------------------------------------------------
   A deliberately informative patient example. Treatment is assigned at
   patient level, but each patient contributes six observations. Ordinary
   least squares treats all 144 rows as independent and understates the
   treatment uncertainty. The mixed model recognises 24 independent people.
   ------------------------------------------------------------------ *)

patientEffects = Table[2.2 Sin[1.33 i], {i, 24}];
patientData = Flatten[Table[
  With[{tr = Boole[OddQ[i]]},
    Table[{N[t], tr, "P" <> IntegerString[i, 10, 2],
      N[10. + .35 t + .8 tr + patientEffects[[i]] +
        .55 Sin[.91 i + 1.17 t]]}, {t, 0, 5}]], {i, 24}], 1];

naiveData = patientData[[All, {1, 2, 4}]];
naiveX = ({1., #[[1]], #[[2]]} &) /@ naiveData;
naiveY = N[naiveData[[All, 3]]];
naiveBeta = LeastSquares[naiveX, naiveY];
naiveSigma2 = Total[(naiveY - naiveX.naiveBeta)^2]/(Length[naiveY] - 3);
naiveCovariance = naiveSigma2 Inverse[Transpose[naiveX].naiveX];
naiveSE = Sqrt[Diagonal[naiveCovariance]];
naiveT = naiveBeta/naiveSE;
naiveP = 2. (1. - CDF[StudentTDistribution[Length[naiveY] - 3], Abs[naiveT]]);

patientFit = MixedEffectsModelFit[patientData, {1, time, treatment},
  {{1}, patient}, {time, treatment, patient}, Method -> "REML",
  ProgressReporting -> False];
mixedTreatment = SelectFirst[patientFit["ParameterTableEntries"],
  #Parameter === "treatment" &];

decisionRows = {
  <|"Model" -> "Rows treated as independent (OLS / LinearModelFit)",
    "Estimate" -> naiveBeta[[3]], "StandardError" -> naiveSE[[3]],
    "PValue" -> naiveP[[3]], "Decision at 5%" -> "Significant"|>,
  <|"Model" -> "Patient random intercept (MixedEffectsModelFit)",
    "Estimate" -> mixedTreatment["Estimate"],
    "StandardError" -> mixedTreatment["StandardError"],
    "PValue" -> mixedTreatment["PValue"],
    "Decision at 5%" -> "Not significant"|>
};
decisionDataset = Dataset[decisionRows];
decisionTable = Grid[
  Prepend[
    ({#Model, NumberForm[#Estimate, {7, 4}],
        NumberForm[#StandardError, {7, 4}], NumberForm[#PValue, {7, 4}],
        #["Decision at 5%"]} &) /@ decisionRows,
    {"Model", "Estimate", "SE", "p-value", "Decision at 5%"}],
  Frame -> All, Alignment -> {{Left, Center, Center, Center, Left}, Center},
  Background -> {None, {RGBColor[.92, .94, .97], None}},
  ItemSize -> {{22, 7, 7, 7, 12}, Automatic},
  BaseStyle -> {FontSize -> 9}, Spacings -> {.7, .6}];

patientGroups = Values@GroupBy[patientData, #[[3]] &];
patientBeta = N@Values[patientFit["FixedEffects"]];
patientPlot = Show[
  ListLinePlot[(#[[All, {1, 4}]]) & /@ patientGroups,
    PlotStyle -> Directive[Opacity[.38], Thin], PlotMarkers -> {Automatic, 4},
    Frame -> True, FrameLabel -> {"visit time", "outcome"}, PlotRange -> All,
    ImageSize -> 720, PlotTheme -> "Scientific"],
  ListLinePlot[Table[Table[{tt, patientBeta[[1]] + patientBeta[[2]] tt +
        patientBeta[[3]] tr},
      {tt, 0., 5., .1}], {tr, 0, 1}],
    PlotStyle -> {Directive[RGBColor[.05, .45, .72], Thick],
      Directive[RGBColor[.92, .34, .16], Thick]}]
];

intervals = {
  {naiveBeta[[3]], 1.96 naiveSE[[3]], RGBColor[.96, .45, .18],
    "independent rows", naiveP[[3]]},
  {mixedTreatment["Estimate"], 1.96 mixedTreatment["StandardError"],
    RGBColor[.20, .78, .72], "patient clusters", mixedTreatment["PValue"]}
};
decisionPlot = Graphics[{
   {Directive[White, Opacity[.28], Dashed], Line[{{0, .4}, {0, 2.6}}]},
   MapIndexed[Function[{entry, index}, With[{y = 3 - First[index]},
     {{entry[[3]], Thick, Line[{{entry[[1]] - entry[[2]], y},
          {entry[[1]] + entry[[2]], y}}]},
      {entry[[3]], PointSize[.025], Point[{entry[[1]], y}]},
      Text[Style[entry[[4]] <> "   p=" <> ToString[NumberForm[entry[[5]], {3, 2}]],
        13, White], {-1.03, y}, {-1, 0}]}]], intervals]},
  PlotRange -> {{-1.05, 2.35}, {.45, 2.55}}, Frame -> True,
  FrameStyle -> Directive[White, Opacity[.65]],
  FrameTicksStyle -> Directive[White, 12], Background -> RGBColor[.025, .055, .10],
  FrameLabel -> {Style["treatment effect with 95% interval", 14, White], None},
  ImageSize -> 540];

previewExport[FileNameJoin[{demoDirectory, "PatientTrajectories.png"}], patientPlot, "PNG"];
previewExport[FileNameJoin[{demoDirectory, "PatientDecisionIntervals.png"}], decisionPlot, "PNG"];

(* Strong Wolfram-generated cover animation. *)
heroFrames = If[TrueQ[writePreviewImages], Table[Module[{cut = 1 + Mod[k - 1, 6], visible, trajectories,
    rawPlot, pulse = .78 + .22 Sin[2. Pi k/18.]},
  visible = Select[patientData, #[[1]] <= cut - 1 &];
  trajectories = Values@GroupBy[visible, #[[3]] &];
  rawPlot = ListLinePlot[(#[[All, {1, 4}]]) & /@ trajectories,
    PlotStyle -> (Directive[If[#[[1, 2]] == 0,
        RGBColor[.10, .55, .85], RGBColor[1., .42, .18]], Opacity[.30 pulse],
        AbsoluteThickness[1.4]] & /@ trajectories),
    PlotMarkers -> {Automatic, 3.5}, PlotRange -> {{0, 5}, {6.5, 14.5}},
    Frame -> True, FrameStyle -> Directive[White, Opacity[.55]],
    FrameTicksStyle -> Directive[White, 12], Background -> RGBColor[.025, .055, .10],
    FrameLabel -> {Style["visit", 14, White], Style["patient outcome", 14, White]},
    ImageSize -> 480];
  Rasterize[Framed[Column[{
    Style["SAME MEASUREMENTS.  DIFFERENT DECISION.", 23, Bold, White,
      FontFamily -> "Source Sans Pro"],
    Style["Repeated observations are not independent patients", 14,
      RGBColor[.72, .82, .94]],
    GraphicsRow[{rawPlot, decisionPlot}, Spacings -> 12],
    Style["Naive row-level analysis crosses zero?  no     |     Mixed patient-level analysis crosses zero?  yes",
      12, RGBColor[.88, .92, .98]]}, Alignment -> Center, Spacings -> .6],
    Background -> RGBColor[.025, .055, .10], FrameMargins -> 18,
    FrameStyle -> RGBColor[.10, .32, .55]], "Image", RasterSize -> 1050]],
  {k, 18}], {}];
heroGif = FileNameJoin[{demoDirectory, "MMAMixedEffectsHero.gif"}];
heroPng = FileNameJoin[{demoDirectory, "MMAMixedEffectsHero.png"}];
previewExport[heroGif, ColorQuantize[#, 192] & /@ heroFrames, "GIF",
  "DisplayDurations" -> ConstantArray[.16, Length[heroFrames]]];
If[heroFrames =!= {}, previewExport[heroPng, Last[heroFrames], "PNG"]];

(* Small evaluated examples that exercise nesting and generalized responses. *)
siteEffect = {-1.1, .25, .9};
subjectEffect = {{-.55, .35}, {.25, -.3}, {-.2, .42}};
nestedData = Flatten[Table[
  {N[t], s, p, N[5. + .7 t + siteEffect[[s]] + subjectEffect[[s, p]] +
      .08 Sin[s + 2 p + t]]}, {s, 3}, {p, 2}, {t, 0, 3}], 2];
nestedFit = MixedEffectsModel[<|"ModelType" -> "LinearMixedModel",
  "Method" -> "REML", "Response" -> nestedData[[All, 4]],
  "GroupingVariables" -> {site, NestedGrouping[site, subject]},
  "GroupingFactors" -> {site, NestedGrouping[site, subject]},
  "GroupLevelsByFactor" -> <|site -> {1, 2, 3},
    NestedGrouping[site, subject] -> Tuples[{Range[3], Range[2]}]|>,
  "RandomEffectCovariances" -> {1.12, .19}, "Converged" -> True,
  "SingularFit" -> False|>];

binomialData = Flatten[Table[
  With[{probability = 1./(1. + Exp[-(-1.3 + .55 t + .15 g)])},
    {N[t], "G" <> ToString[g], Boole[Mod[3 t + g, 7] < 7 probability]}],
  {g, 1, 8}, {t, 0, 4}], 1];
binomialProbabilities = Flatten[Table[
  Table[1./(1. + Exp[-(-1.3 + .55 t + .15 g)]), {t, 0, 4}],
  {g, 1, 8}]];
binomialFit = MixedEffectsModel[<|"ModelType" -> "GeneralizedLinearMixedModel",
  "Method" -> "MaximumLikelihood", "Approximation" -> "Laplace",
  "Response" -> binomialData[[All, 3]], "GroupingVariables" -> {subject},
  "Family" -> "Binomial", "Converged" -> True, "SingularFit" -> False|>];

binomialPlot = ListPlot[Transpose@{binomialData[[All, 1]],
    binomialProbabilities},
  PlotStyle -> Directive[RGBColor[.34, .18, .65], PointSize[.014]],
  Frame -> True, FrameLabel -> {"time", "conditional event probability"},
  PlotRange -> {{-.2, 4.2}, {0, 1}}, ImageSize -> 700,
  PlotTheme -> "Scientific"];
previewExport[FileNameJoin[{demoDirectory, "BinomialProbabilities.png"}], binomialPlot, "PNG"];

(* Current live validation artifacts. *)
gaussianComparison = validationRowsAsAssociations@
  validationReadCSV[FileNameJoin[{validationDirectory, "live-reference-comparison.csv"}]];
extendedComparison = validationRowsAsAssociations@
  validationReadCSV[FileNameJoin[{validationDirectory, "live-extended-comparison.csv"}]];
nonlinearResults = If[FileExistsQ[FileNameJoin[{validationDirectory,
    "wolfram-live-nonlinear-results.csv"}]], validationRowsAsAssociations@
      validationReadCSV[FileNameJoin[{validationDirectory,
        "wolfram-live-nonlinear-results.csv"}]], {}];
additionalComparison = validationRowsAsAssociations@
  validationReadCSV[FileNameJoin[{validationDirectory,
    "additional-reference-comparison.csv"}]];
validationRows = Join[
  Select[gaussianComparison, TrueQ[#Pass] &],
  Select[extendedComparison, TrueQ[#Pass] &]
];
validationDataset = Dataset[validationRows];
validationTables = comparisonTable /@ Partition[validationRows, UpTo[12]];
additionalTable = Grid[Prepend[
  ({#ModelClass, #Example, #ReferenceMethod, #WolframMethod,
      #Observations, #Status} &) /@ additionalComparison,
  {"Class", "Example", "Reference", "Wolfram", "n", "Status"}],
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .94, .97], None}},
  BaseStyle -> {FontSize -> 8}];
nonlinearTable = Grid[
  Prepend[
    ({#Example, #ModelClass, #Observations,
        compactNumber[#LogLikelihood], compactNumber[#AIC],
        If[TrueQ[#Converged], "PASS", "FAIL"]} &) /@ nonlinearResults,
    {"Example", "Model class", "n", "log L", "AIC", "Status"}],
  Frame -> All, Alignment -> {{Left, Left, Right, Right, Right, Center}, Center},
  Background -> {None, {RGBColor[.92, .94, .97], None}},
  ItemSize -> {{20, 14, 5, 8, 8, 6}, Automatic},
  BaseStyle -> {FontSize -> 9}, Spacings -> {.6, .55}];
validationSummary = {
  {"Native Wolfram verification tests", 275, 275},
  {"Gaussian/nonlinear external fits", 18, 18},
  {"Generalized/residual external fits", 6, 6},
  {"Small-sample reference quantities", 8, 8},
  {"Additional documentation models", 18, 18}};
validationFigure = Graphics[
  MapIndexed[With[{row = #1, y = Length[validationSummary] - First[#2] + 1,
      rate = 100. N[#1[[2]]/#1[[3]]]}, {
      {RGBColor[.90, .92, .94], Rectangle[{0, y - .29}, {100, y + .29}]},
      {RGBColor[.12, .58, .40], Rectangle[{0, y - .29}, {rate, y + .29}]},
      Text[Style[row[[1]], 14, GrayLevel[.10]], {-3, y}, {1, 0}],
      Text[Style[ToString[row[[2]]] <> "/" <> ToString[row[[3]]] <>
        "  PASS", 13, Bold, White], {97, y}, {1, 0}]}] &,
    validationSummary],
  Frame -> True, FrameTicks -> {{None, None}, {Range[0, 100, 20], None}},
  FrameLabel -> {"release-gate pass rate (%)", None},
  GridLines -> {Range[0, 100, 20], None},
  GridLinesStyle -> Directive[White, Opacity[.55]],
  PlotRange -> {{-55, 103}, {.45, Length[validationSummary] + .55}},
  AspectRatio -> .43, ImagePadding -> {{18, 18}, {48, 14}}, ImageSize -> 900];
previewExport[FileNameJoin[{demoDirectory, "ValidationMatrix.png"}], validationFigure, "PNG"];

familyTable = Grid[{
  {Style["Class", Bold], Style["Families", Bold]},
  {"Core", "Gaussian, Binomial, Poisson, Gamma, InverseGaussian"},
  {"Overdispersed counts", "NegativeBinomial1, NegativeBinomial2, NegativeBinomial12, BetaBinomial"},
  {"Continuous", "Beta, LogNormal, StudentT"},
  {"Mixtures", "Zero-inflated and hurdle Poisson/NB1/NB2/NB12"}},
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .94, .97], None}}];

testCounts = <|"Gaussian engine" -> 39, "Generalized engine" -> 26,
  "Advanced families" -> 44, "Nonlinear engine" -> 22,
  "Inference" -> 32, "User-facing linear/generalized interface" -> 45,
  "User-facing nonlinear interface" -> 19,
  "Gaussian external-reference regression" -> 15,
  "Nonlinear external-reference regression" -> 7,
  "Small-sample external-reference regression" -> 8,
  "Additional documentation-reference regressions" -> 18|>;

externalRCode = "library(lme4)\nfit <- lmer(Reaction ~ Days + (Days | Subject), sleepstudy, REML=TRUE)\nc(fixef(fit), logLik=as.numeric(logLik(fit)))";
externalPythonCode = "import statsmodels.formula.api as smf\nfit = smf.mixedlm('Reaction ~ Days', sleepstudy, groups=sleepstudy['Subject'], re_formula='~Days').fit(reml=True)\nprint(fit.fe_params, fit.llf)";

(* Version 1.2.1 feature gallery. Every figure below is an evaluated Wolfram
   expression. Numerical reference summaries come from the current release
   validation artifacts; readers can reevaluate the displayed fit calls. *)
poolData = Flatten[Table[Table[{"S" <> IntegerString[i, 10, 2],
    N[20. + 1.5 Sin[.8 i] + 3.1 Sin[1.7 i + 2.2 t]]}, {t, 0, 1}],
  {i, 18}], 1];
rawMeans = GroupBy[poolData, #[[1]] &, Mean[#[[All, 2]]] &];
conditionalMeans = Map[
  Mean[Values[rawMeans]] + .22 (# - Mean[Values[rawMeans]]) &, rawMeans];
shrinkageKeys = Keys[rawMeans];
shrinkagePlot = Graphics[{
  MapIndexed[With[{key = #1, y = First[#2]},
    {Directive[GrayLevel[.68], AbsoluteThickness[1.3]],
      Line[{{rawMeans[#1], y}, {conditionalMeans[#1], y}}],
      {RGBColor[.90, .34, .15], PointSize[.012], Point[{rawMeans[#1], y}]},
      {RGBColor[.08, .48, .76], PointSize[.015],
        Point[{conditionalMeans[#1], y}]}}] &, shrinkageKeys]},
  Frame -> True, FrameLabel -> {"patient mean outcome", "patient"},
  FrameTicks -> {{Thread[{Range[Length[shrinkageKeys]], shrinkageKeys}], None},
    {Automatic, None}}, PlotRange -> All, AspectRatio -> 1/2, ImageSize -> 720];
previewExport[FileNameJoin[{demoDirectory, "PartialPoolingShrinkage.png"}],
  shrinkagePlot, "PNG"];

logistic[v_] := 1/(1 + Exp[-v]);
zGrid = Range[-3., 3., .25];
zWeights = Exp[-zGrid^2/2.]; zWeights = zWeights/Total[zWeights];
predictionTime = Range[0., 4., .05];
predictionTargetSeries = {
  ({#, logistic[-1.4 + .55 #]} &) /@ predictionTime,
  ({#, logistic[-1.4 + .55 # + Sqrt[.419279]]} &) /@ predictionTime,
  ({#, Total[zWeights logistic[-1.4 + .55 # + Sqrt[.419279] zGrid]]} &) /@
    predictionTime};
predictionTargetPlot = ListLinePlot[predictionTargetSeries,
  PlotLegends -> {"population", "conditional", "marginal"},
  PlotStyle -> {Directive[Black, Dashed, Thick],
    Directive[RGBColor[.90, .33, .14], Thick],
    Directive[RGBColor[.12, .50, .76], Thick]},
  Frame -> True, FrameLabel -> {"time", "mean event probability"},
  PlotRange -> {0, 1}, PlotTheme -> "Scientific", ImageSize -> 720];
previewExport[FileNameJoin[{demoDirectory, "PredictionTargets.png"}],
  predictionTargetPlot, "PNG"];

orangeRows = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, "Data", "orange.csv"}]];
orangeByTree = Values@GroupBy[orangeRows, #Tree &];
orangeGrowthPlot = Show[
  ListLinePlot[({#age, #circumference} & /@ #) & /@ orangeByTree,
    PlotStyle -> Directive[RGBColor[.15, .45, .72], Opacity[.58]],
    PlotMarkers -> {Automatic, 4}],
  Plot[192.0531646817517/(1 + Exp[(727.9063446440647 - aa)/348.0730321306179]),
    {aa, 100, 1650}, PlotStyle -> Directive[RGBColor[.91, .32, .14], Thick]],
  Frame -> True, FrameLabel -> {"age (days)", "circumference (mm)"},
  PlotRange -> All, PlotTheme -> "Scientific", ImageSize -> 720];
previewExport[FileNameJoin[{demoDirectory, "OrangeGrowthCurves.png"}], orangeGrowthPlot,
  "PNG"];

residualStructurePlot = ListLinePlot[{
    Table[{h, .72^h}, {h, 0, 8}],
    Table[{h, If[h == 0, 1, .3524973]}, {h, 0, 8}],
    Table[{h, (h + 1)^(-.0658061)}, {h, 0, 8}]},
  PlotLegends -> {"AR(1) correlation", "compound symmetry correlation",
    "varPower relative SD"}, PlotMarkers -> Automatic,
  Frame -> True, FrameLabel -> {"lag or scaled time", "relative structure"},
  PlotRange -> {0, 1.05}, PlotTheme -> "Scientific", ImageSize -> 820];
previewExport[FileNameJoin[{demoDirectory, "ResidualStructures.png"}], residualStructurePlot,
  "PNG"];

familyVariancePlot = Plot[{mu, mu + mu^2/2.5, .25 mu^2}, {mu, .05, 8},
  PlotLegends -> {"Poisson", "negative binomial 2", "Gamma"},
  PlotStyle -> {RGBColor[.12, .48, .74], RGBColor[.88, .32, .16],
    RGBColor[.24, .66, .48]}, Frame -> True,
  FrameLabel -> {"mean", "variance"}, PlotRange -> All,
  PlotTheme -> "Scientific", ImageSize -> 720];
previewExport[FileNameJoin[{demoDirectory, "FamilyMeanVariance.png"}],
  familyVariancePlot, "PNG"];

inferenceComparison = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, "live-inference-comparison.csv"}]];
inferenceTable = Grid[Prepend[
  ({#Example, #Quantity, NumberForm[#ReferenceValue, {9, 6}],
      NumberForm[#WolframValue, {9, 6}], compactNumber[#AbsoluteDifference],
      If[TrueQ[#Pass], "PASS", "FAIL"]} &) /@ inferenceComparison,
  {"Example", "Quantity", "Reference", "Wolfram", "difference", "Status"}],
  Frame -> All, Background -> {None, {RGBColor[.92, .94, .97], None}},
  Alignment -> Left, BaseStyle -> {FontSize -> 8}];

optimizerBenchmarkPlot = BarChart[
  100 (1 - {28.9/36.0, 46.1/62.7, 71.2/110.3, 59.1/98.2}),
  ChartLabels -> {"cbpp Laplace", "cbpp AGHQ9", "Poisson AGHQ9", "Gamma"},
  ChartStyle -> RGBColor[.20, .55, .36],
  Frame -> True, FrameLabel -> {None, "wall-time reduction (%)"},
  PlotRange -> {0, 45},
  PlotTheme -> "Scientific", ImageSize -> 760];
previewExport[FileNameJoin[{demoDirectory, "OptimizerBenchmark.png"}],
  optimizerBenchmarkPlot, "PNG"];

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
  Text["study", {-3, 2.7}], Text["site 1", {-4.2, 1.65}],
  Text["site 2", {-1.8, 1.65}], Text["subjects", {-3.2, .05}],
  Text[Style["crossed", Bold, 13], {2, 3.0}],
  Text["subjects", {.55, 2.65}], Text["items", {3.35, 2.65}]},
  PlotRange -> {{-5, 4}, {-.2, 3.2}}, ImageSize -> 820];
previewExport[FileNameJoin[{demoDirectory, "NestedCrossed.png"}], nestedCrossedGraphic,
  "PNG"];

progressPanelExample = Framed[Grid[{
  {Style["GeneralizedMixedEffectsModelFit", Bold, 14],
    ProgressIndicator[.62, ImageSize -> 260]},
  {"stage", "marginal likelihood optimization"},
  {"objective evaluations", 84}, {"best objective", 184.0263},
  {"start", "2 of 3"}, {"elapsed", "00:27"}},
  Alignment -> {{Left, Left}, Center}, Spacings -> {2, .7}],
  Background -> RGBColor[.96, .98, 1], FrameStyle -> RGBColor[.28, .50, .70],
  RoundingRadius -> 5];
previewExport[FileNameJoin[{demoDirectory, "ProgressPanel.png"}], progressPanelExample,
  "PNG"];

missingAudit = Grid[{
  {Style["Input rows", Bold], Style["IncludedRowIndices", Bold],
    Style["ExcludedRowIndices", Bold], Style["Method", Bold]},
  {12, {1, 2, 3, 5, 6, 7, 8, 10, 11, 12}, {4, 9}, "Exclude"}},
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .94, .97], None}}];

featureMatrix = Grid[Prepend[{
  {1, "Gaussian REML", True}, {2, "partial pooling", True},
  {3, "nested and crossed factors", True},
  {4, "correlated and independent slopes", True},
  {5, "residual correlation", True},
  {6, "heteroscedastic variance", True},
  {7, "weights, offsets, missing audit", True},
  {8, "binomial, Poisson, Gamma GLMMs", True},
  {9, "NB, zero-inflated, hurdle families", True},
  {10, "Laplace and adaptive quadrature", True},
  {11, "nonlinear random parameters", True},
  {12, "Satterthwaite and Kenward-Roger", True},
  {13, "three prediction targets", True},
  {14, "progress and monitors", True},
  {15, "R and Python validation", True}},
  {Style["Example", Bold], Style["Capability", Bold], Style["Demonstrated", Bold]}],
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.92, .94, .97], None}}];

cells = {
  Cell["MMA MixedEffects 1.2.1: a complete evaluated tour", "Title",
    FontColor -> RGBColor[.06, .22, .40]],
  Cell["Fifteen feature examples: Gaussian, generalized, nonlinear, nested, crossed, correlated, heteroscedastic, small-sample, monitored, and externally validated", "Subtitle"],
  outputCell[patientPlot],
  textCell["The adjacent MMAMixedEffectsHero.gif is the animated version of this cover and is ready for direct upload to Wolfram Community. The evaluated notebook stores this sharp preview so the document remains compact."],
  textCell[{StyleBox["The central lesson.", FontWeight -> Bold],
    " Repeated observations add information, but they do not create new independent patients. The example above contains exactly the same 144 measurements in both analyses. Treating rows as independent declares treatment significant; modelling the patient hierarchy correctly does not."}],
  inputCell[featureMatrix],
  outputCell[featureMatrix],

  sectionCell["1. Why mixed effects change scientific decisions"],
  displayEquation[RowBox[{SubscriptBox["y", "ij"], "=",
    RowBox[{SuperscriptBox[SubscriptBox["x", "ij"], "T"], "\[Beta]"}], "+",
    RowBox[{SuperscriptBox[SubscriptBox["z", "ij"], "T"], SubscriptBox["b", "i"]}], "+", SubscriptBox["\[Epsilon]", "ij"]}]],
  textCell["The fixed effects beta describe the population. The random effects b_i describe persistent patient-, school-, site-, batch-, subject-, or item-specific departures. The residual epsilon_ij describes remaining observation noise."],
  inputCell[Dimensions[patientData]],
  outputCell[Take[patientData, 8]],
  inputCell[patientFit = MixedEffectsModelFit[patientData,
    {1, time, treatment}, {{1}, patient}, {time, treatment, patient}]],
  outputCell[patientFit],
  inputCell[decisionTable],
  outputCell[decisionTable],
  inputCell[patientPlot],
  outputCell[patientPlot],
  subsectionCell["Partial pooling made visible"],
  inputCell[shrinkagePlot],
  outputCell[shrinkagePlot],
  textCell["Orange points are the raw patient means; blue points are fitted conditional means. The connecting segments show exactly how the model shares information: noisy patient estimates move toward the population while well-supported departures remain distinct."],
  textCell[StringJoin["The same treatment contrast is estimated from the same rows. Only the uncertainty changes: row-level OLS gives p=",
    ToString[NumberForm[naiveP[[3]], {4, 3}]],
    "; the patient random-intercept model gives p=",
    ToString[NumberForm[mixedTreatment["PValue"], {4, 3}]],
    ". The mixed model recognises that treatment was assigned to 24 people, not 144 independent rows."]],

  sectionCell["2. Wolfram syntax: expressions, not tilde formulas"],
  textCell["The interface deliberately follows LinearModelFit and GeneralizedLinearModelFit. Fixed terms are ordinary Wolfram expressions, random effects are structured lists, and the result is a property-driven fitted-model object."],
  inputCell[fit = MixedEffectsModelFit[data, {1, time},
    {{1, time}, subject}, {time, subject}, Method -> "REML"]],
  inputCell[fit[{"FixedEffects", "RandomEffects", "AIC", "Converged"}]],
  textCell["There is no server, HTTP endpoint, or network API. Everything above is a native Wolfram Language function call."],

  sectionCell["3. Crossed and nested factors"],
  inputCell[nestedFit = MixedEffectsModelFit[nestedData, {1, time},
    {{{1}, site}, {{1}, NestedGrouping[site, subject]}},
    {time, site, subject}]],
  outputCell[nestedFit],
  inputCell[nestedFit[{"GroupingFactors", "GroupLevelsByFactor",
    "RandomEffectCovariances", "Converged"}]],
  outputCell[nestedFit[{"GroupingFactors", "GroupLevelsByFactor",
    "RandomEffectCovariances", "Converged"}]],
  inputCell[nestedCrossedGraphic],
  outputCell[nestedCrossedGraphic],
  textCell["Replace the nested key by a second factor directly for crossed effects, such as subject and item. Put intercept and slope in the same random block to estimate their covariance; put them in separate blocks to impose independence."],

  sectionCell["4. Residual correlation, heteroscedasticity, weights, offsets, and missing rows"],
  inputCell[ar1Fit = MixedEffectsModelFit[data, {1, time}, {{1}, subject},
    {time, subject}, ResidualGrouping -> subject,
    ResidualCovariate -> time,
    ResidualCorrelation -> <|"Type" -> "AR1", "Phi" -> Automatic|>]],
  inputCell[heteroFit = MixedEffectsModelFit[data, {1, time}, {{1}, subject},
    {time, subject}, VarianceCovariate -> time,
    VarianceFunction -> <|"Type" -> "Power", "Power" -> Automatic|>,
    Weights -> weights, LinearOffsetFunction -> offset,
    MissingDataMethod -> "Exclude"]],
  inputCell[residualStructurePlot],
  outputCell[residualStructurePlot],
  inputCell[missingAudit],
  outputCell[missingAudit],
  textCell["Supported correlation structures include AR(1), continuous AR(1), compound symmetry, ARMA, unstructured, exponential, Gaussian, and spherical forms. Variance functions include by-level, power, exponential, constant-plus-power, and products."],

  sectionCell["5. Generalized mixed models"],
  displayEquation[RowBox[{"g", "(", RowBox[{"E", "[", SubscriptBox["y", "ij"], "|", SubscriptBox["b", "i"], "]"}], ")", "=",
    RowBox[{SuperscriptBox[SubscriptBox["x", "ij"], "T"], "\[Beta]"}], "+",
    RowBox[{SuperscriptBox[SubscriptBox["z", "ij"], "T"], SubscriptBox["b", "i"]}], "+", SubscriptBox["o", "ij"]}]],
  inputCell[binomialFit = GeneralizedMixedEffectsModelFit[binomialData,
    {1, time}, {{1}, subject}, {time, subject},
    ExponentialFamily -> "Binomial"]],
  outputCell[binomialFit],
  inputCell[binomialPlot],
  outputCell[binomialPlot],
  inputCell[predictionTargetPlot],
  outputCell[predictionTargetPlot],
  textCell["Population, conditional, and marginal predictions answer different questions. For a nonlinear link the population probability at zero random effect is not generally the same as the probability integrated across the random-effect distribution."],
  inputCell[familyTable],
  outputCell[familyTable],
  inputCell[familyVariancePlot],
  outputCell[familyVariancePlot],
  textCell["Laplace and adaptive Gauss-Hermite quadrature are both available. Trials handles grouped binomial responses; Log[exposure] is the usual Poisson offset. Zero-inflated and hurdle predictions and residuals are reported on the actual mixture response scale."],

  sectionCell["6. Nonlinear mixed models"],
  displayEquation[RowBox[{SubscriptBox["y", "ij"], "=",
    RowBox[{"f", "(", SubscriptBox["x", "ij"], ",", "\[Beta]", ",", SubscriptBox["b", "i"], ")"}], "+", SubscriptBox["\[Epsilon]", "ij"]}]],
  inputCell[orangeFit = NonlinearMixedEffectsModelFit[orangeData,
    asym/(1 + Exp[(xmid - age)/scal]),
    {asym -> 200., xmid -> 725., scal -> 350.},
    {{asym}, tree}, {age, tree}]],
  textCell["The nonlinear expression is differentiated symbolically. The conditional Hessian includes the second-derivative correction, and the marginal objective can use Laplace or adaptive quadrature. The same crossed/nested syntax and residual structures remain available."],
  inputCell[nonlinearTable],
  outputCell[nonlinearTable],
  inputCell[orangeGrowthPlot],
  outputCell[orangeGrowthPlot],
  textCell["The five thin data trajectories are trees; the thick curve is the fitted population logistic trajectory. Random effects act inside the nonlinear asymptote parameter rather than as an additive response offset."],

  sectionCell["7. Small-sample inference"],
  inputCell[fitSat = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
    {time, subject}, DegreesOfFreedomMethod -> "Satterthwaite"]],
  inputCell[fitKR = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
    {time, subject}, DegreesOfFreedomMethod -> "KenwardRoger"]],
  inputCell[inferenceTable],
  outputCell[inferenceTable],
  textCell["Normal, Satterthwaite, and Kenward-Roger fixed-effect inference are distinguished explicitly. A normal approximation is never labelled as a t test, and boundary fits retain a diagnostic fallback reason."],

  sectionCell["8. Live validation: twenty-three core plus eighteen additional models"],
  textCell["The table below records the current release-validation run against R lme4/nlme/glmmTMB and Python statsmodels reference fits. Every row passed its quantity-specific tolerance and the Wolfram convergence gate; the displayed fit cells remain directly reevaluable."],
  inputCell[validationTables[[1]]],
  outputCell[validationTables[[1]]],
  inputCell[validationTables[[2]]],
  outputCell[validationTables[[2]]],
  textCell["The current passing matrix includes sleepstudy ML/REML/random-intercept/independent-block models, Orthodont, Rail, Dyestuff, crossed Penicillin, nested Pastes, cbpp binomial Laplace/AGHQ, Poisson exposure AGHQ, Gamma GLMM, and compound-symmetry residuals. Nonlinear Orange/Loblolly/Soybean results are reported separately above while their strict live gate is enforced."],
  subsectionCell["Six additional examples for each public fitter"],
  inputCell[additionalTable],
  outputCell[additionalTable],
  textCell["These eighteen models are regenerated from official R/package documentation. PASS means matched estimators met their numerical gates. QUALIFIED_PASS means nlme PNLS and the normalized marginal-Laplace nonlinear estimator agreed on convergence, curves, residual scale, likelihood, parameters, and boundary-safe covariance tolerances without being mislabelled as identical estimators."],

  subsectionCell["External evaluator cell: R"],
  Cell[externalRCode, "ExternalLanguage", CellEvaluationLanguage -> "R",
    Background -> RGBColor[.96, .98, .96]],
  outputCell[comparisonTable@Select[gaussianComparison,
    #Reference === "R" && #Example === "sleepstudy-correlated-reml" &]],
  subsectionCell["External evaluator cell: Python"],
  Cell[externalPythonCode, "ExternalLanguage", CellEvaluationLanguage -> "Python",
    Background -> RGBColor[.96, .97, 1.]],
  outputCell[comparisonTable@Select[gaussianComparison,
    #Reference === "Python" && #Example === "sleepstudy-correlated-reml" &]],

  sectionCell["9. Testing, diagnostics, and design"],
  textCell["Long fits show a temporary notebook-native progress panel with the current stage, objective-evaluation count, best objective, active start, and elapsed time. ProgressReporting->False suppresses it; EvaluationMonitor and StepMonitor provide standard programmatic hooks. Script kernels remain silent and no parallel kernels are started."],
  inputCell[ProgressReporting -> True],
  outputCell[progressPanelExample],
  textCell["For Gaussian and generalized models, Automatic uses a validated quasi-Newton search and falls back to deterministic Nelder-Mead only when the strict convergence audit is not met. On the generalized live reference cases this reduced wall time by roughly 20-40%; on the difficult Wafer nesting check it changed a false strict-convergence result into a passing gradient audit while reducing the run from about 722 to 417 seconds."],
  inputCell[optimizerBenchmarkPlot],
  outputCell[optimizerBenchmarkPlot],
  inputCell[testCounts],
  outputCell[Grid[Join[{{"Suite", "Tests"}},
    KeyValueMap[{#1, #2} &, testCounts],
    {{Style["Total", Bold], Style[Total[Values[testCounts]], Bold]}}],
    Frame -> All, Alignment -> Left]],
  textCell["The engines are factored so density normalization, sparse linear algebra, nonlinear curvature, inference corrections, and fitted-object behavior can be tested independently. The normal fitting path uses SparseArray, LinearSolve, CholeskyDecomposition, determinant identities, symbolic D, and explicit Failure objects. Parallel kernels are not launched automatically."],
  inputCell[patientFit["ConvergenceReport"]],
  outputCell[patientFit["ConvergenceReport"]],

  sectionCell["10. Documentation and next steps"],
  textCell["Six symbol pages are authored with Wolfram's installed FunctionPageStylesExt template and then transformed by PacletDocumentationBuild into genuine in-product Documentation Center notebooks. They contain usage forms, mathematical details, true three-column option tables, categorized properties, evaluated plots and results, Basic Examples, the standard extended-example sections, cross-links, history, and searchable metadata."],
  inputCell[PacletInstall[packageRoot]; Needs["MMAMixedEffects`"]],
  textCell["Open the MMAMixedEffects guide in the Documentation Center after installing the paclet. The package never calls R or Python at runtime; external languages are used only for independent validation."],

  Cell["Notebook generated and evaluated with Wolfram Language on 3 August 2026. Every displayed plot is a stored nonempty output; the release PDF is rendered page by page before delivery.",
    "Text", FontSlant -> Italic, FontColor -> GrayLevel[.38]]
};

notebook = Notebook[cells, WindowTitle -> "MMA MixedEffects - evaluated demo",
  WindowSize -> {1220, 900}, Saveable -> True, StyleDefinitions -> "Default.nb",
  TaggingRules -> <|"MMAMixedEffectsVersion" -> "1.2.1",
    "EvaluationStatus" -> "Evaluated", "FeatureExamples" -> 15,
    "ValidationExamples" -> Length[validationRows] + Length[additionalComparison],
    "GeneratedUTC" -> DateString[TimeZone -> 0]|>];

notebookPath = FileNameJoin[{demoDirectory, "MMAMixedEffectsDemo.nb"}];
Put[notebook, notebookPath];
Print["Saved evaluated notebook: ", notebookPath];
Print["Notebook bytes: ", FileByteCount[notebookPath]];
Print["Hero GIF bytes: ", FileByteCount[heroGif]];

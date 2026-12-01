(* Build Wolfram-style reference pages and guide for MMAMixedEffects.
   The structure follows current system reference pages: usage, detailed
   notes, three-column option tables, categorized fitted-model properties,
   Basic Examples, Scope, Generalizations & Extensions, Options,
   Applications, Properties & Relations, Possible Issues, Neat Examples,
   See Also, Tech Notes, Guides, Related Links, and history metadata. *)

documentationRoot = DirectoryName[ExpandFileName[$InputFileName]];
englishRoot = FileNameJoin[{documentationRoot, "English"}];
symbolDirectory = FileNameJoin[{englishRoot, "ReferencePages", "Symbols"}];
guideDirectory = FileNameJoin[{englishRoot, "Guides"}];
Scan[If[!DirectoryQ[#], CreateDirectory[#, CreateIntermediateDirectories -> True]] &,
  {symbolDirectory, guideDirectory}];

documentationPlotLabelStyle = Directive[FontFamily -> "Source Sans Pro",
  FontSize -> 12, GrayLevel[.10]];
documentationPlotTickStyle = Directive[FontFamily -> "Source Sans Pro",
  FontSize -> 11, GrayLevel[.18]];
Scan[(SetOptions[#, LabelStyle -> documentationPlotLabelStyle,
      FrameTicksStyle -> documentationPlotTickStyle,
      TicksStyle -> documentationPlotTickStyle]) &,
  {Plot, ListPlot, ListLinePlot, BarChart, Graphics}];

ClearAll[codeBoxes, inlineFormula, usageCell, notesCell, optionTable,
  propertyTable, exampleCells, standardExampleHeader, linksGroup,
  primaryExamplesGroup, extendedExamplesGroup, metadataCells, functionPage];

codeBoxes[code_String] := Module[{held},
  held = Quiet[Check[ToExpression["(" <> code <> "\n)", InputForm,
    HoldComplete], $Failed]];
  If[held === $Failed, StyleBox[code, FontFamily -> "Source Code Pro"],
    held /. HoldComplete[expression_] :> ToBoxes[Defer[expression], StandardForm]]
];

inlineFormula[code_String] := Cell[BoxData[codeBoxes[code]], "InlineFormula"];

usageCell[rows_List] := Cell[TextData@Flatten@MapIndexed[
  Function[{row, index}, Join[
    {Cell["   ", "ModInfo"], inlineFormula[row[[1]]],
      " \[LineSeparator]", row[[2]]},
    If[First[index] < Length[rows], {"\n"}, {}]]], rows], "Usage"];

notesCell[text_String] := Cell[text, "Notes"];

optionTable[rows_List] := Cell[BoxData[GridBox[
  ({Cell["      ", "ModInfo"],
      Cell[BoxData[codeBoxes[#[[1]]]], "TableText"],
      Cell[BoxData[codeBoxes[#[[2]]]], "TableText"],
      Cell[#[[3]], "TableText"]} &) /@ rows,
  GridBoxAlignment -> {"Columns" -> {{Left}}}]], "3ColumnTableMod"];

propertyTable[rows_List] := Cell[BoxData[GridBox[
  ({Cell["      ", "ModInfo"],
      Cell[BoxData[codeBoxes[#[[1]]]], "TableText"],
      Cell[#[[2]], "TableText"]} &) /@ rows,
  GridBoxAlignment -> {"Columns" -> {{Left}}}]], "2ColumnTableMod"];

exampleCells[examples_List] := Flatten@MapIndexed[Function[{example, index},
  Module[{input, output, group, delimiter},
    input = Cell[BoxData[codeBoxes[example[[2]]]], "Input"];
    output = If[Length[example] >= 3 && example[[3]] =!= None,
      Cell[BoxData@ToBoxes[
        If[StringQ[example[[3]]], Style[example[[3]], GrayLevel[.35]],
          example[[3]]], StandardForm], "Output", GeneratedCell -> True,
        CellAutoOverwrite -> True], Nothing];
    group = If[output === Nothing, input,
      Cell[CellGroupData[{input, output}, Open]]];
    delimiter = If[First[index] < Length[examples],
      {Cell["", "ExampleDelimiter"]}, {}];
    Join[{Cell[example[[1]], "ExampleText"], group}, delimiter]
  ]], examples];

standardExampleHeader[title_String, style_String] := Cell[BoxData[
  InterpretationBox[Cell[title, style], $Line = 0; Null]], style];

linksGroup[title_String, {}, sectionStyle_String, cellStyle_String,
    prefix_String] := Nothing;

(* Entries are either "Name" (display text == link target) or
   "Display Name" -> "LinkTarget" when the registered paclet URI differs
   from the display text. *)
linksGroup[title_String, names_List, sectionStyle_String, cellStyle_String,
    prefix_String] := Cell[CellGroupData[{
  Cell[title, sectionStyle],
  Cell[TextData@Riffle[(ButtonBox[Replace[#, (label_ -> _) :> label],
      BaseStyle -> "Link",
      ButtonData -> ("paclet:MMAMixedEffects/" <> prefix <>
        Replace[#, (_ -> target_) :> target])] &) /@ names,
    Cell[TextData[StyleBox[" \[FilledVerySmallSquare] ",
      "InlineSeparator"]]]], cellStyle]}, Open]];

primaryExamplesGroup[examples_List] := Cell[CellGroupData[Join[{
  Cell[BoxData[InterpretationBox[GridBox[{{
    StyleBox["Examples", "PrimaryExamplesSection"],
    ButtonBox[RowBox[{RowBox[{"More", " ", "Examples"}], " ",
      "\[RightTriangle]"}], BaseStyle -> "ExtendedExamplesLink",
      ButtonData :> "ExtendedExamples"]}}], $Line = 0; Null]],
    "PrimaryExamplesSection"]}, exampleCells[examples]], Open]];

extendedExamplesGroup[sections_List] := Cell[CellGroupData[Join[{
  Cell["More Examples", "ExtendedExamplesSection",
    CellTags -> "ExtendedExamples"]}, Flatten@Map[Function[section,
      {Cell[CellGroupData[Join[{standardExampleHeader[section[[1]],
        "ExampleSection"]}, exampleCells[section[[2]]]], Open]]}], sections]], Open]];

metadataCells[name_String, keywords_List] := {
  Cell[TextData[{"New in: ", Cell["1.0", "HistoryData", CellTags -> "New"],
    " | Modified in: ", Cell["1.2.4", "HistoryData", CellTags -> "Modified"],
    " | Obsolete in: ", Cell[" ", "HistoryData", CellTags -> "Obsolete"]}],
    "History"],
  Cell[CellGroupData[{Cell["Categorization", "CategorizationSection"],
    Cell["Symbol", "Categorization", CellLabel -> "Entity Type"],
    Cell["MMAMixedEffects", "Categorization", CellLabel -> "Paclet Name"],
    Cell["MMAMixedEffects`", "Categorization", CellLabel -> "Context"],
    Cell["MMAMixedEffects/ref/" <> name, "Categorization",
      CellLabel -> "URI"]}, Closed]],
  Cell[CellGroupData[{Cell["Keywords", "KeywordsSection"],
    Cell[StringRiffle[keywords, ", "], "Keywords"]}, Closed]],
  Cell[CellGroupData[{Cell["Syntax Templates", "TemplatesSection"],
    Cell[BoxData[""], "Template", CellLabel -> "Additional Function Template"],
    Cell[BoxData[""], "Template", CellLabel -> "Arguments Pattern"],
    Cell[BoxData[""], "Template", CellLabel -> "Local Variables"],
    Cell[BoxData[""], "Template", CellLabel -> "Color Equal Signs"]}, Closed]]
};

packageRoot = DirectoryName[documentationRoot];
demoDirectory = FileNameJoin[{packageRoot, "Demo"}];
validationDirectory = FileNameJoin[{packageRoot, "Validation"}];

orangeLines = Rest@ReadList[FileNameJoin[{validationDirectory, "Data", "orange.csv"}],
  Record];
orangeRows = ToExpression[StringSplit[StringReplace[#, "\"" -> ""], ","]] & /@
  orangeLines;
orangeGroups = Values@GroupBy[orangeRows, #[[2]] &];
orangePlot = Show[
  ListPlot[(#[[All, {1, 3}]]) & /@ orangeGroups,
    PlotStyle -> Directive[RGBColor[.18, .45, .70], Opacity[.62]],
    PlotMarkers -> {Automatic, 5}],
  Plot[192.0531646817517/(1 + Exp[(727.9063446440647 - a)/348.0730321306179]),
    {a, 100, 1650}, PlotStyle -> Directive[RGBColor[.89, .31, .15], Thick]],
  Frame -> True, FrameLabel -> {"age (days)", "circumference (mm)"},
  PlotRange -> All, PlotTheme -> "Scientific", ImageSize -> 520];

BlockRandom[
  SeedRandom[6, Method -> "MersenneTwister"];
  docPatientIntercepts = RandomVariate[NormalDistribution[0., 2.2], 24];
  docIIDErrors = RandomVariate[NormalDistribution[0., .55], {24, 6}];
];
docPatientData = Flatten[Table[With[{tr = Boole[OddQ[i]]},
  Table[{N[t], tr, "P" <> IntegerString[i, 10, 2],
    N[10. + .35 t - .20 tr + .30 tr t + docPatientIntercepts[[i]] +
      docIIDErrors[[i, t + 1]]]}, {t, 0, 5}]], {i, 24}], 1];
docPatientGroups = Values@GroupBy[docPatientData, #[[3]] &];
patientTrajectoryPlot = Show[
  ListLinePlot[(#[[All, {1, 4}]]) & /@ docPatientGroups,
    PlotStyle -> Directive[Opacity[.34], Thin], PlotMarkers -> {Automatic, 3}],
  Plot[{10.2988403435488 + .362358281008224 t,
      10.2988403435488 + .362358281008224 t - .0974337067243053 +
        .30507331788909 t}, {t, 0, 5},
    PlotStyle -> {Directive[RGBColor[.08, .44, .74], Thick],
      Directive[RGBColor[.90, .31, .14], Thick]}],
  Frame -> True, FrameLabel -> {"visit time", "outcome"}, PlotRange -> All,
  PlotTheme -> "Scientific", ImageSize -> 520];

docBinomialData = Flatten[Table[
  With[{p = 1/(1 + Exp[-(-1.3 + .55 t + .15 g)])},
    {N[t], "G" <> ToString[g], p}], {g, 1, 8}, {t, 0, 4}], 1];
binomialProbabilityPlot = ListPlot[
  Values@GroupBy[docBinomialData, #[[2]] &, #[[All, {1, 3}]] &],
  Joined -> True, PlotMarkers -> Automatic, Frame -> True,
  FrameLabel -> {"time", "conditional event probability"},
  PlotRange -> {0, 1}, PlotTheme -> "Scientific", ImageSize -> 520];

familyVariancePlot = Plot[{mu, mu + mu^2/2.5, .25 mu^2}, {mu, .05, 8},
  PlotLegends -> {"Poisson", "negative binomial 2", "Gamma"},
  PlotStyle -> {RGBColor[.12, .48, .74], RGBColor[.88, .32, .16],
    RGBColor[.24, .66, .48]}, Frame -> True,
  FrameLabel -> {"mean", "variance"}, PlotRange -> All,
  PlotTheme -> "Scientific", ImageSize -> 520];

predictionTargetPlot = Plot[
  Evaluate@{1/(1 + Exp[-(-1.1 + .55 x)]),
    1/(1 + Exp[-(-1.1 + .55 x + .75)]),
    Mean@Table[1/(1 + Exp[-(-1.1 + .55 x + u)]),
      {u, {-1.15, -.67, -.32, 0., .32, .67, 1.15}}]}, {x, 0, 6},
  PlotLegends -> {"population", "conditional group", "marginal"},
  PlotStyle -> {Directive[Black, Dashed, Thick],
    Directive[RGBColor[.88, .32, .16], Thick],
    Directive[RGBColor[.15, .55, .78], Thick]}, Frame -> True,
  FrameLabel -> {"time", "event probability"}, PlotRange -> {0, 1},
  PlotTheme -> "Scientific", ImageSize -> 520];

residualStructurePlot = ListLinePlot[
  {Table[{lag, .72^lag}, {lag, 0, 8}],
    Table[{lag, Exp[-lag/2.8]}, {lag, 0, 8}],
    Table[{lag, If[lag == 0, 1, .35]}, {lag, 0, 8}]},
  PlotLegends -> {"AR(1)", "continuous AR(1)", "compound symmetry"},
  PlotMarkers -> Automatic, Frame -> True,
  FrameLabel -> {"within-group lag", "residual correlation"},
  PlotRange -> {0, 1.05}, PlotTheme -> "Scientific", ImageSize -> 520];

nestedHierarchy = Graph[
  {"Study" -> "Site 1", "Study" -> "Site 2", "Site 1" -> "Subject 1A",
    "Site 1" -> "Subject 1B", "Site 2" -> "Subject 2A",
    "Site 2" -> "Subject 2B"}, VertexLabels -> "Name",
  GraphLayout -> "LayeredDigraphEmbedding", ImageSize -> 520,
  VertexStyle -> {"Study" -> RGBColor[.12, .40, .66],
    "Site 1" -> RGBColor[.26, .62, .78], "Site 2" -> RGBColor[.26, .62, .78]},
  EdgeStyle -> GrayLevel[.45]];

patientResult = Grid[{
  {Style["visit-5 analysis", Bold], Style["contrast", Bold], Style["SE", Bold],
    Style["normal-Wald p-value", Bold], Style["decision", Bold]},
  {"independent rows", 1.4279, .5755, .0131, "significant"},
  {"patient random intercept", 1.4279, .8004, .0744, "not significant"}},
  Frame -> All, Background -> {None, {LightGray, White, RGBColor[.93, .97, 1]}},
  Alignment -> Left];

cbppResult = Grid[{
  {Style["quantity", Bold], Style["Laplace", Bold], Style["AGHQ(9)", Bold]},
  {"period 1 intercept", -1.398532, -1.399230},
  {"period 2 contrast", -.992333, -.991404},
  {"herd variance", .412498, .419279},
  {"log likelihood", -92.026284, -91.983372}}, Frame -> All,
  Background -> {None, {LightGray, White}}, Alignment -> Left];

nonlinearResult = Grid[{
  {Style["parameter", Bold], Style["estimate", Bold]},
  {"asym", 192.053165}, {"xmid", 727.906345}, {"scal", 348.073032},
  {"tree variance", 1001.490673}, {"residual variance", 61.512847},
  {"log likelihood", -131.571885}}, Frame -> All,
  Background -> {None, {LightGray, White}}, Alignment -> Left];

docVisualExamples = <|
  "MixedEffectsModelFit" -> {
    {"Fit a treatment-by-time patient random-intercept model with seeded IID residual errors:",
      "patientFit=MixedEffectsModelFit[patientData,{1,time,treatment,time treatment},{{1},patient},{time,treatment,patient},Method->\"REML\"]",
      Style["MixedEffectsModel[GaussianLinear, REML, 144 observations, 24 groups]", Bold]},
    {"Compare an illustrative visit-5 contrast with a row-independent fit:",
      "rowFit=LinearModelFit[patientData[[All,{1,2,4}]],{1,time,treatment,time treatment},{time,treatment}];\nc={0.,0.,1.,5.};\nsummary[beta_,cov_]:=With[{e=c.beta,s=Sqrt[c.cov.c]},{e,s,2(1-CDF[NormalDistribution[],Abs[e/s]])}];\n{summary[Values[rowFit[\"BestFitParameters\"]],rowFit[\"CovarianceMatrix\"]],summary[Values[patientFit[\"FixedEffects\"]],patientFit[\"FixedEffectCovariance\"]]}", patientResult},
    {"Visualize all patient trajectories and the population trends:",
      "Show[ListLinePlot[patientTrajectories],populationCurves]",
      patientTrajectoryPlot},
    {"Residual correlation is a separately modelled source of dependence:",
      "ListLinePlot[{Table[{h,.72^h},{h,0,8}],Table[{h,Exp[-h/2.8]},{h,0,8}],Table[{h,If[h==0,1,.35]},{h,0,8}]}]",
      residualStructurePlot}},
  "GeneralizedMixedEffectsModelFit" -> {
    {"Fit grouped binomial counts using adaptive Gauss-Hermite quadrature:",
      "cbppFit=GeneralizedMixedEffectsModelFit[cbppData,{1,p2,p3,p4},{{1},herd},{p2,p3,p4,herd,size},ExponentialFamily->\"Binomial\",Trials->size,LikelihoodApproximation->\"AdaptiveGaussHermite\",QuadratureOrder->9]",
      Style["MixedEffectsModel[GeneralizedLinearMixedModel, AdaptiveGaussHermite]", Bold]},
    {"Laplace and nine-point adaptive quadrature agree closely on the cbpp estimates:",
      "cbppFit[{\"FixedEffects\",\"RandomEffectCovariances\",\"LogLikelihood\"}]",
      cbppResult},
    {"Plot response-scale conditional probabilities:",
      "ListPlot[Transpose@{binomialData[[All,1]],binomialFit[\"ConditionalPredictedResponse\"]}]",
      binomialProbabilityPlot}},
  "NonlinearMixedEffectsModelFit" -> {
    {"Fit the Orange logistic growth model with a tree-specific asymptote:",
      "orangeFit=NonlinearMixedEffectsModelFit[orangeData,asym/(1+Exp[(xmid-age)/scal]),{asym->200.,xmid->725.,scal->350.},{{asym},tree},{age,tree}]",
      Style["MixedEffectsModel[GaussianNonlinear, Laplace, 35 observations]", Bold]},
    {"Obtain estimates and likelihood diagnostics:",
      "orangeFit[{\"FixedEffects\",\"RandomEffectCovariances\",\"ResidualVariance\",\"LogLikelihood\"}]",
      nonlinearResult},
    {"Overlay the fitted population curve on the five observed tree trajectories:",
      "Show[ListPlot[orangeByTree],Plot[orangeFit[<|age->a,tree->\"new\"|>],{a,100,1650}]]",
      orangePlot}},
  "MixedEffectsModel" -> {
    {"Extract several properties at once as an Association:",
      "fit[{\"FixedEffects\",\"AIC\",\"Converged\",\"Warnings\"}]",
      <|"FixedEffects" -> <|"1" -> 251.405105, "days" -> 10.467286|>,
        "AIC" -> 1755.628272, "Converged" -> True, "Warnings" -> {}|>},
    {"Distinguish population, known-group conditional, and marginal predictions:",
      "Plot[Evaluate@predictionFunctions,{time,0,6},PlotLegends->{\"population\",\"conditional group\",\"marginal\"}]",
      predictionTargetPlot}},
  "MixedEffectsFamily" -> {
    {"Compare mean-variance relationships represented by three families:",
      "Plot[{mu,mu+mu^2/2.5,.25mu^2},{mu,.05,8},PlotLegends->{\"Poisson\",\"NegativeBinomial2\",\"Gamma\"}]",
      familyVariancePlot},
    {"Inspect the explicit NB2 parameter convention:",
      "KeyTake[MixedEffectsFamily[<|\"Family\"->\"NegativeBinomial2\",\"Size\"->2.5|>],{\"Family\",\"Parameters\",\"WeightInterpretation\",\"OffsetScale\"}]",
      <|"Family" -> "NegativeBinomial2", "Parameters" -> <|"Size" -> 2.5|>,
        "WeightInterpretation" -> "Frequency", "OffsetScale" -> "Link"|>}},
  "NestedGrouping" -> {
    {"Represent subjects nested within sites explicitly:",
      "NestedGrouping[site,subject]", NestedGrouping["Site 1", "Subject A"]},
    {"Visualize the hierarchy represented by the composite keys:",
      "Graph[{\"Study\"->\"Site 1\",\"Site 1\"->\"Subject 1A\",\"Study\"->\"Site 2\",\"Site 2\"->\"Subject 2A\"}]",
      nestedHierarchy}}
|>;

docInitializations = <|
  "MixedEffectsModelFit" -> "Needs[\"MMAMixedEffects`\"]; BlockRandom[SeedRandom[6,Method->\"MersenneTwister\"];patientIntercepts=RandomVariate[NormalDistribution[0.,2.2],24];iidErrors=RandomVariate[NormalDistribution[0.,.55],{24,6}]];patientData=Flatten[Table[With[{tr=Boole[OddQ[i]]},Table[{N[t],tr,\"P\"<>IntegerString[i,10,2],N[10.+.35t-.20tr+.30tr t+patientIntercepts[[i]]+iidErrors[[i,t+1]]]},{t,0,5}]],{i,24}],1];",
  "GeneralizedMixedEffectsModelFit" -> "Needs[\"MMAMixedEffects`\"]; root=PacletObject[\"MMAMixedEffects\"][\"Location\"]; raw=Rest@Import[FileNameJoin[{root,\"Validation\",\"Data\",\"cbpp.csv\"}],\"CSV\"]; cbppData=({Boole[#[[1]]==\"2\"],Boole[#[[1]]==\"3\"],Boole[#[[1]]==\"4\"],#[[2]],#[[4]],#[[3]]}&/@raw);",
  "NonlinearMixedEffectsModelFit" -> "Needs[\"MMAMixedEffects`\"]; root=PacletObject[\"MMAMixedEffects\"][\"Location\"]; raw=Rest@Import[FileNameJoin[{root,\"Examples\",\"OrangeData.csv\"}],\"CSV\"]; orangeData=({#[[1]],#[[2]],#[[3]]}&/@raw);",
  "MixedEffectsModel" -> "Needs[\"MMAMixedEffects`\"];",
  "MixedEffectsFamily" -> "Needs[\"MMAMixedEffects`\"];",
  "NestedGrouping" -> "Needs[\"MMAMixedEffects`\"];"
|>;

functionPage[spec_Association] := Module[
  {name = spec["Name"], summary = spec["Summary"], content, categories,
   sections, basic, extended, optionContent, objectGroup},
  categories = Flatten[Map[Function[category,
    {notesCell[category[[1]]], propertyTable[category[[2]]]}],
    Lookup[spec, "PropertyCategories", {}]]];
  sections = Lookup[spec, "ExampleSections", {}];
  basic = Lookup[docVisualExamples, name, {}];
  extended = Select[sections, First[#] =!= "Basic Examples" &];
  optionContent = If[Lookup[spec, "Options", {}] === {},
    {notesCell[name <> " has no options."]},
    {notesCell["The following options can be given:"],
      optionTable[spec["Options"]]}];
  objectGroup = Cell[CellGroupData[Join[
    {Cell[name, "ObjectName"], usageCell[spec["Usage"]]},
    notesCell /@ Prepend[spec["Details"], summary <> "."], optionContent,
    If[categories === {}, {}, Join[{notesCell[
      "The fitted object supports the following property groups:"]}, categories]]],
    Open]];
  content = Join[metadataCells[name, Lookup[spec, "Keywords", {}]],
    {objectGroup,
      linksGroup["See Also", Lookup[spec, "SeeAlso", {}],
        "SeeAlsoSection", "SeeAlso", "ref/"],
      linksGroup["Tech Notes", Lookup[spec, "TechNotes", {}],
        "TechNotesSection", "Tutorials", "tutorial/"],
      linksGroup["Related Guides", Lookup[spec, "Guides",
        {"MMA MixedEffects" -> "MMAMixedEffects"}], "MoreAboutSection",
        "MoreAbout", "guide/"],
      linksGroup["Related Links", Lookup[spec, "RelatedLinks", {}],
        "RelatedLinksSection", "RelatedLinks", "ref/"],
      Cell[CellGroupData[{Cell["Examples Initialization",
        "ExamplesInitializationSection"],
        Cell[BoxData[codeBoxes[Lookup[docInitializations, name,
          "Needs[\"MMAMixedEffects`\"];"]]], "ExampleInitialization"]}, Open]],
      primaryExamplesGroup[basic], extendedExamplesGroup[extended]}];
  Notebook[content, WindowTitle -> name,
    Saveable -> True,
    TaggingRules -> <|"Paclet" -> "MMAMixedEffects"|>,
    CellContext -> "Global`",
    StyleDefinitions -> FrontEnd`FileName[{"Wolfram"},
      "FunctionPageStylesExt.nb", CharacterEncoding -> "UTF-8"]]
];

commonOptions = {
  {"Weights", "Automatic", "Observation weights. Gaussian fitters interpret these as inverse residual-variance weights; generalized fitters report their frequency-weight interpretation."},
  {"LinearOffsetFunction", "None", "A scalar, vector, function, or Wolfram expression added to the linear predictor."},
  {"MissingDataMethod", "\"Exclude\"", "Use \"Exclude\" for recorded listwise deletion or \"Fail\" to reject missing input."},
  {"MaxIterations", "600", "Maximum outer optimizer iterations."},
  {"AccuracyGoal", "Automatic", "Accuracy goal passed to the selected numerical optimizer."},
  {"PrecisionGoal", "Automatic", "Precision goal passed to the selected numerical optimizer."},
  {"WorkingPrecision", "MachinePrecision", "Accepted for compatibility; fits use machine precision and other settings produce a message."},
  {"OptimizationMethod", "Automatic", "Use the validated model-specific optimizer strategy, or request a supported explicit optimizer method."},
  {"OptimizationStarts", "3", "Number of deterministic starts; the fit with the smallest valid objective is retained."},
  {"ConvergenceTolerance", "10^-5", "Tolerance for the scaled projected-gradient convergence gate."},
  {"ConfidenceLevel", ".95", "Confidence level used for reported fixed-effect intervals."},
  {"ProgressReporting", "Automatic", "Show a live notebook progress panel with the current stage, objective evaluations, best objective, start number, and elapsed time. Automatic is silent without a notebook front end."},
  {"EvaluationMonitor", "None", "An expression evaluated after each uncached marginal-objective evaluation; use RuleDelayed for side effects."},
  {"StepMonitor", "None", "An expression evaluated after each completed outer optimization start; use RuleDelayed for side effects."}
};

generalizedCommonOptions = commonOptions /. {
  {"OptimizationMethod", "Automatic", _String} ->
    {"OptimizationMethod", "Automatic", "Automatic begins with quasi-Newton optimization and uses a deterministic Nelder-Mead fallback when the strict convergence audit is not met; an explicit method disables this selection."}};

nonlinearCommonOptions = commonOptions /. {
  "ConvergenceTolerance", "10^-5", _String} -> {
  "ConvergenceTolerance", "5*10^-5",
  "Nonlinear scaled projected-gradient tolerance; this is forty times tighter than the 0.002 check used by lme4 while avoiding false failure labels at machine precision."};

residualOptions = {
  {"ResidualCorrelation", "None", "Within-block correlation: AR1, ContinuousAR1, CompoundSymmetry, ARMA, Unstructured, Exponential, Gaussian, or Spherical."},
  {"ResidualGrouping", "Automatic", "Expression defining independent residual blocks; Automatic uses the first grouping structure."},
  {"ResidualCovariate", "Automatic", "Time index or coordinate vector used by temporal or spatial residual correlation."},
  {"VarianceFunction", "\"Identity\"", "Relative residual standard deviations: Identity, ByLevel, Power, Exponential, ConstantPower, or Product."},
  {"VarianceCovariate", "Automatic", "Numeric covariate used by a variance function."},
  {"VarianceStrata", "Automatic", "Levels used by a ByLevel variance function."}
};

commonProperties = {
  {"Data and design", {
    {"\"Data\"", "Rows used for fitting after missing-data processing."},
    {"\"Variables\"", "Ordered predictor and grouping variables."},
    {"\"IncludedRowIndices\"", "Original row indices retained for fitting."},
    {"\"ExcludedRowIndices\"", "Original row indices excluded from fitting."},
    {"\"FixedEffectsDesignMatrix\"", "Fixed-effect design matrix."},
    {"\"RandomEffectsDesignMatrix\"", "Sparse random-effect design matrix."}}},
  {"Fixed effects", {
    {"\"FixedEffects\"", "Association of fixed-effect estimates."},
    {"\"ParameterTableEntries\"", "Machine-readable parameter inference entries."},
    {"\"FixedEffectCovariance\"", "Estimated covariance matrix of fixed effects."},
    {"\"FixedEffectCorrelationMatrix\"", "Corresponding correlation matrix."}}},
  {"Random and residual effects", {
    {"\"RandomEffects\"", "Conditional modes grouped by random-effect structure."},
    {"\"RandomEffectCovariances\"", "Association of estimated covariance matrices."},
    {"\"ResidualVariance\"", "Gaussian residual variance, when applicable."},
    {"\"ResidualParameterEstimates\"", "Estimated residual correlation and variance-function parameters."}}},
  {"Predictions and residuals", {
    {"\"PopulationPredictedResponse\"", "Training predictions with random effects set to zero."},
    {"\"ConditionalPredictedResponse\"", "Training predictions using conditional random effects."},
    {"\"MarginalPredictedResponse\"", "Response-scale predictions integrated over random effects."},
    {"\"Residuals\"", "Conditional response residuals."},
    {"\"PearsonResiduals\"", "Variance-standardized residuals."},
    {"\"DevianceResiduals\"", "Signed deviance residuals when defined."}}},
  {"Likelihood and diagnostics", {
    {"\"LogLikelihood\"", "Constants-inclusive maximized or approximated log likelihood."},
    {"\"AIC\"", "Akaike information criterion."},
    {"\"BIC\"", "Bayesian information criterion."},
    {"\"ConvergenceReport\"", "Gradient, error, optimizer, mode, and tolerance diagnostics."},
    {"\"Converged\"", "True only when documented numerical gates pass."},
    {"\"SingularFit\"", "Whether a random-effect covariance lies on a rank boundary."},
    {"\"Warnings\"", "Statistical and numerical warnings retained with the fit."}}
  }
};

linearSpec = <|
  "Name" -> "MixedEffectsModelFit",
  "Summary" -> "fits Gaussian linear mixed-effects models using Wolfram expressions",
  "Usage" -> {
    {"MixedEffectsModelFit[data,fixed,{random,group},vars]", "fits a Gaussian model with one grouping structure."},
    {"MixedEffectsModelFit[data,fixed,{{random1,group1},{random2,group2},...},vars]", "fits crossed, nested, or independent random-effect structures."},
    {"MixedEffectsModelFit[...,Method->\"ML\"]", "uses maximum likelihood instead of restricted maximum likelihood."}},
  "Details" -> {
    "Rows of data contain values for vars in order followed by one numeric response.",
    "The model is y = X beta + Z b + epsilon, with b distributed as multivariate normal with covariance G and epsilon distributed as multivariate normal with residual covariance R.",
    "fixed is a list of ordinary Wolfram basis expressions such as {1,x,x^2}; no formula or tilde parser is introduced.",
    "A random specification {terms,group} gives a correlated coefficient vector for terms at every observed group level.",
    "Separate random specifications are additive. Different factors are crossed; NestedGrouping constructs an explicit composite nested level; repeated factors in separate specifications produce independent covariance blocks.",
    "The ordinary fitting path keeps X, Z, and the relative covariance factor sparse, whitens independent residual blocks, and uses determinant/Woodbury identities instead of forming a global dense marginal covariance. Each residual-correlation block is dense, so a single very large residual group retains dense block cost.",
    "ML and REML likelihoods include all normalizing and residual-whitening determinant terms.",
    "Weights are inverse residual-variance weights: Var(epsilon_i) is proportional to 1/weight_i.",
    "Residual correlation and heteroscedastic variance functions follow nlme-style within-group semantics and can be estimated jointly when their parameters are Automatic.",
    "With OptimizationMethod->Automatic, Gaussian fits begin with quasi-Newton optimization and use deterministic Nelder-Mead refinement if the strict projected-gradient audit is not met.",
    "MissingDataMethod->\"Exclude\" records every removed row; no silent imputation is performed.",
    "DegreesOfFreedomMethod can request normal, Satterthwaite, or Kenward-Roger fixed-effect inference for applicable Gaussian REML fits.",
    "Known-group predictions can include conditional random effects. NewGroupAction->\"Population\" uses zero random effect; \"Fail\" rejects unseen levels.",
    "Converged, SingularFit, and optimizer termination are distinct diagnostics."},
  "Options" -> Join[{
    {"Method", "\"REML\"", "Use \"REML\" or \"ML\"."},
    {"DegreesOfFreedomMethod", "\"Normal\"", "Use \"Normal\", \"Satterthwaite\", or \"KenwardRoger\" fixed-effect inference."}},
    residualOptions, commonOptions],
  "PropertyCategories" -> commonProperties,
  "ExampleSections" -> {
    {"Basic Examples", {
      {"Fit correlated subject intercepts and slopes:", "fit=MixedEffectsModelFit[data,{1,time},{{1,time},subject},{time,subject}]", "MixedEffectsModel[LinearMixedModel, REML]"},
      {"Request the fixed-effect table:", "fit[\"ParameterTableEntries\"]", "A list of parameter inference associations."},
      {"Compare population and conditional predictions:", "fit[{\"PopulationPredictedResponse\",\"ConditionalPredictedResponse\"}]", "An Association containing two numeric vectors."}}},
    {"Scope", {
      {"Cross subject and item intercepts:", "crossed=MixedEffectsModelFit[data,{1,x},{{{1},subject},{{1},item}},{x,subject,item}]", "A two-factor mixed model."},
      {"Nest classroom within school:", "nested=MixedEffectsModelFit[data,{1,x},{{{1},school},{{1},NestedGrouping[school,classroom]}},{x,school,classroom}]", "Separate school and school/classroom variance components."},
      {"Fit independent intercept and slope blocks:", "independent=MixedEffectsModelFit[data,{1,x},{{{1},subject},{{x},subject}},{x,subject}]", "The two random blocks have zero imposed covariance."},
      {"Use an AR(1) residual model:", "ar1=MixedEffectsModelFit[data,{1,time},{{1},subject},{time,subject},ResidualGrouping->subject,ResidualCovariate->time,ResidualCorrelation-><|\"Type\"->\"AR1\",\"Phi\"->Automatic|>]", "The fitted residual parameter is stored in ResidualParameterEstimates."},
      {"Fit power heteroscedasticity:", "hetero=MixedEffectsModelFit[data,{1,time},{{1},subject},{time,subject},VarianceCovariate->time,VarianceFunction-><|\"Type\"->\"Power\",\"Power\"->Automatic|>]", "Residual standard deviation varies with |time|."}}},
    {"Generalizations & Extensions", {
      {"Use a spatial exponential residual correlation:", "spatial=MixedEffectsModelFit[data,{1,x},{{1},site},{x,site,coord},ResidualGrouping->site,ResidualCovariate->coord,ResidualCorrelation-><|\"Type\"->\"Exponential\",\"Range\"->Automatic,\"Nugget\"->Automatic|>]", "Distances may be one- or multidimensional."},
      {"Combine variance functions:", "VarianceFunction-><|\"Type\"->\"Product\",\"Factors\"->{<|\"Type\"->\"ByLevel\",\"Ratios\"->ratios|>,<|\"Type\"->\"Power\",\"Power\"->p|>}|>", "Relative standard deviations multiply."}}},
    {"Options", {
      {"Use maximum likelihood for fixed-effect model comparison:", "fitML=MixedEffectsModelFit[data,{1,time},{{1,time},subject},{time,subject},Method->\"ML\"]", "ML fit."},
      {"Exclude incomplete rows and inspect the audit trail:", "fit=MixedEffectsModelFit[data,{1,x},{{1},group},{x,group},MissingDataMethod->\"Exclude\"];fit[\"ExcludedRowIndices\"]", "Original row indices."},
      {"Request Kenward-Roger inference:", "fitKR=MixedEffectsModelFit[data,{1,time},{{1,time},subject},{time,subject},DegreesOfFreedomMethod->\"KenwardRoger\"]", "Adjusted covariance and denominator degrees of freedom where applicable."},
      {"Show or suppress live progress:", "fit=MixedEffectsModelFit[data,{1,time},{{1},subject},{time,subject},ProgressReporting->True]", "A temporary notebook progress panel is shown while fitting."}}},
    {"Applications", {
      {"Predict an observed patient and a new patient:", "{fit[<|time->4,patient->\"P12\"|>],fit[<|time->4,patient->\"new\"|>,NewGroupAction->\"Population\"]}", "Conditional and population predictions."},
      {"Reproduce the nlme Machines worker-block example with treatment-coded machines:", "machinesFit=MixedEffectsModelFit[machines,{1,Boole[machineCode==2],Boole[machineCode==3]},{{1},worker},{worker,machineCode}]", "Reference beta = {52.355556,7.966667,13.916667}; worker variance = 26.486998."},
      {"Fit the nlme Oats split-plot design with variety nested inside block:", "oatsFit=MixedEffectsModelFit[oats,{1,nitro},{{{1},block},{{1},NestedGrouping[block,variety]}},{block,variety,nitro}]", "Reference beta = {81.872222,73.666667}; nested variances = {210.4234,121.1028}."},
      {"Combine a quadratic trajectory, correlated dog slopes, and side nested within dog in Pixel:", "pixelFit=MixedEffectsModelFit[pixel,{1,day,day^2},{{{1,day},dog},{{1},NestedGrouping[dog,side]}},{dog,side,day}]", "Reference beta = {1073.339138,6.129597,-.367350}."},
      {"Add serial correlation to the nlme Ovary harmonic model:", "ovaryFit=MixedEffectsModelFit[ovary,{1,Sin[2Pi time],Cos[2Pi time]},{{{1},mare},{{Sin[2Pi time]},mare}},{mare,time,occasion},ResidualGrouping->mare,ResidualCovariate->occasion,ResidualCorrelation-><|\"Type\"->\"AR1\",\"Phi\"->Automatic|>]", "Reference AR(1) phi = .572187; log likelihood = -774.723958."},
      {"Stress boundary handling with the deeply nested nlme Wafer polynomial model:", "waferFit=MixedEffectsModelFit[wafer,{1,voltage,voltage^2},waferRandomStructures,{wafer,site,voltage}]", "Several legitimate variance estimates lie near zero; the reference residual variance is .013316."},
      {"Fit the 861-row statsmodels Dietox pig-growth example:", "dietoxFit=MixedEffectsModelFit[dietox,{1,time},{{1,time},pig},{pig,time}]", "Reference beta = {15.738650,6.939014}; residual variance = 6.037450."}}},
    {"Properties & Relations", {
      {"Inspect convergence separately from singularity:", "fit[{\"Converged\",\"SingularFit\",\"ConvergenceReport\",\"Warnings\"}]", "A diagnostic Association."}}},
    {"Possible Issues", {
      {"Reject a new group when population fallback is inappropriate:", "fit[<|time->4,subject->\"new\"|>,NewGroupAction->\"Fail\"]", "$Failed with a targeted message."},
      {"Inspect boundary covariance estimates rather than treating them as optimizer failure:", "fit[{\"SingularFit\",\"RandomEffectCovariances\"}]", "Boundary estimates are represented explicitly."},
      {"Inspect the cost of one long correlated residual series:", "KeyTake[fit[\"FixedEffectCovarianceDiagnostics\"],{\"ResidualBlockSizes\",\"LargestResidualBlockSize\",\"DenseResidualBlockWarning\"}]", "Residual correlation is blockwise; a block larger than 256 observations is flagged because its current factorization is dense."}}},
    {"Neat Examples", {
      {"Visualize partial pooling by connecting raw group means to conditional intercepts:", "ListLinePlot[shrinkageSegments,PlotTheme->\"Scientific\",Frame->True]", "A shrinkage map toward the population mean."}}}
  },
  "SeeAlso" -> {"GeneralizedMixedEffectsModelFit", "NonlinearMixedEffectsModelFit", "MixedEffectsModel", "NestedGrouping"},
  "RelatedLinks" -> {"MixedEffectsFamily"},
  "Keywords" -> {"mixed effects", "hierarchical model", "REML", "random effects", "longitudinal"}|>;

generalizedSpec = <|
  "Name" -> "GeneralizedMixedEffectsModelFit",
  "Summary" -> "fits generalized linear mixed-effects models",
  "Usage" -> {
    {"GeneralizedMixedEffectsModelFit[data,fixed,{random,group},vars]", "fits a generalized mixed model."},
    {"GeneralizedMixedEffectsModelFit[...,ExponentialFamily->family]", "specifies the response family."},
    {"GeneralizedMixedEffectsModelFit[...,LikelihoodApproximation->\"AdaptiveGaussHermite\"]", "uses adaptive Gauss-Hermite quadrature."}},
  "Details" -> {
    "The conditional model is g(mu_i) = x_i beta + z_i b + offset_i, with Gaussian random effects.",
    "Core families are Gaussian, Binomial, Poisson, Gamma, and InverseGaussian.",
    "MixedEffectsFamily additionally supplies NegativeBinomial1, NegativeBinomial2, NegativeBinomial12, Beta, BetaBinomial, LogNormal, StudentT, zero-inflated, and hurdle specifications.",
    "Response support, normalized log density, variance, derivatives, simulation metadata, and link functions are owned by each family definition.",
    "Trials supplies integer binomial or beta-binomial totals. Binomial modeled means and residuals are reported on the proportion scale.",
    "Offsets are added on the link/linear-predictor scale; exposure models normally use Log[exposure].",
    "Generalized observation weights multiply log-likelihood contributions and are reported as frequency weights.",
    "Laplace uses the full conditional Hessian at the random-effect mode. AdaptiveGaussHermite recenters and rescales nodes and factors independent components.",
    "MaxQuadraturePoints prevents an unexpectedly large tensor grid; the requested approximation is never silently replaced.",
    "For crossed designs, one connected random-effects component can contain many latent coefficients. AdaptiveGaussHermite then requires QuadratureOrder raised to that component dimension, so Laplace is normally the practical choice and MaxQuadraturePoints fails explicitly before an infeasible grid is built.",
    "PopulationPredictedResponse sets random effects to zero; ConditionalPredictedResponse uses conditional modes; MarginalPredictedResponse integrates response-scale means over random effects.",
    "FixedEffectCovariance is derived from the integrated marginal objective when a stable marginal Hessian is available.",
    "Dispersion, zero-inflation, and hurdle parameters are reported in FamilyParameters with their parameterization metadata.",
    "With OptimizationMethod->Automatic, generalized fits use a faster quasi-Newton search and fall back to deterministic Nelder-Mead if the scaled-gradient convergence audit is not satisfied.",
    "ProgressReporting->Automatic displays a live progress panel in notebooks and stays silent in script kernels."},
  "Options" -> Join[{
    {"ExponentialFamily", "Automatic", "A built-in family name or validated MixedEffectsFamily Association."},
    {"LinkFunction", "Automatic", "Use the family default or a supported explicit link."},
    {"Trials", "Automatic", "Binomial/beta-binomial trial counts as a scalar, vector, function, or expression."},
    {"DispersionParameter", "Automatic", "Positive family dispersion/size/precision parameter, estimated when the family declares it estimable."},
    {"LikelihoodApproximation", "\"Laplace\"", "Use \"Laplace\" or \"AdaptiveGaussHermite\"."},
    {"QuadratureOrder", "7", "Gauss-Hermite nodes per independent active component."},
    {"MaxQuadraturePoints", "200000", "Hard limit on the total requested adaptive quadrature grid."},
    {"InnerMaxIterations", "100", "Maximum conditional-mode iterations."},
    {"DegreesOfFreedomMethod", "\"Normal\"", "Generalized fixed effects use marginal-objective Wald inference."}},
    generalizedCommonOptions],
  "PropertyCategories" -> commonProperties,
  "ExampleSections" -> {
    {"Basic Examples", {
      {"Fit a binomial random-intercept model:", "fit=GeneralizedMixedEffectsModelFit[data,{1,treatment},{{1},clinic},{treatment,clinic},ExponentialFamily->\"Binomial\"]", "MixedEffectsModel[GeneralizedLinearMixedModel, Laplace]"},
      {"Inspect fitted probabilities and residuals:", "fit[{\"ConditionalPredictedResponse\",\"PearsonResiduals\"}]", "Two response-scale numeric vectors."}}},
    {"Scope", {
      {"Fit grouped binomial counts:", "cbpp=GeneralizedMixedEffectsModelFit[data,{1,p2,p3,p4},{{1},herd},{p2,p3,p4,herd,size},ExponentialFamily->\"Binomial\",Trials->size]", "Trials are allowed to vary by row."},
      {"Fit Poisson rates with exposure:", "rates=GeneralizedMixedEffectsModelFit[data,{1,x},{{1},group},{x,group,exposure},ExponentialFamily->\"Poisson\",LinearOffsetFunction->Log[exposure]]", "The offset converts counts to rates."},
      {"Fit Gamma responses with a log link:", "gamma=GeneralizedMixedEffectsModelFit[data,{1,x},{{1},group},{x,group},ExponentialFamily->\"Gamma\",LinkFunction->\"Log\"]", "Positive continuous response model."},
      {"Fit inverse-Gaussian responses:", "ig=GeneralizedMixedEffectsModelFit[data,{1,x},{{1},group},{x,group},ExponentialFamily->\"InverseGaussian\",LinkFunction->\"Log\"]", "Positive skew response model."},
      {"Fit an NB2 count model:", "nb=GeneralizedMixedEffectsModelFit[data,{1,x},{{1},group},{x,group},ExponentialFamily->MixedEffectsFamily[<|\"Family\"->\"NegativeBinomial2\",\"Size\"->2.5|>]]", "Variance is mu + mu^2/size."},
      {"Fit zero-inflated counts:", "zi=GeneralizedMixedEffectsModelFit[data,{1,x},{{1},group},{x,group},ExponentialFamily->ZeroInflatedFamily[\"Poisson\",.2]]", "Marginal residuals use the mixture mean."},
      {"Fit hurdle counts:", "hurdle=GeneralizedMixedEffectsModelFit[data,{1,x},{{1},group},{x,group},ExponentialFamily->HurdleFamily[\"NegativeBinomial2\",.15]]", "Positive counts use a normalized zero-truncated component."}}},
    {"Generalizations & Extensions", {
      {"Use adaptive quadrature:", "aghq=GeneralizedMixedEffectsModelFit[data,{1,x},{{1},group},{x,group},ExponentialFamily->\"Poisson\",LikelihoodApproximation->\"AdaptiveGaussHermite\",QuadratureOrder->9]", "Nodes are centered and scaled at the conditional mode."},
      {"Combine crossed grouping factors:", "crossed=GeneralizedMixedEffectsModelFit[data,{1,x},{{{1},subject},{{1},item}},{x,subject,item},ExponentialFamily->\"Binomial\"]", "Subject and item effects are additive."}}},
    {"Options", {
      {"Inspect a quadrature budget failure explicitly:", "GeneralizedMixedEffectsModelFit[...,LikelihoodApproximation->\"AdaptiveGaussHermite\",QuadratureOrder->15,MaxQuadraturePoints->100]", "$Failed rather than a silent Laplace fallback."},
      {"Exclude unsupported response rows and retain their indices:", "fit=GeneralizedMixedEffectsModelFit[data,{1,x},{{1},group},{x,group},ExponentialFamily->\"Gamma\",MissingDataMethod->\"Exclude\"];fit[\"ExcludedRowIndices\"]", "Row audit."},
      {"Collect one value per objective evaluation:", "Reap[GeneralizedMixedEffectsModelFit[data,{1,x},{{1},group},{x,group},ExponentialFamily->\"Poisson\",EvaluationMonitor:>Sow[AbsoluteTime[]]]][[2,1]]", "EvaluationMonitor follows the standard numerical-function convention."}}},
    {"Applications", {
      {"Compare conditional and marginal probabilities for clustered patients:", "ListPlot[Transpose@{fit[\"ConditionalPredictedResponse\"],fit[\"MarginalPredictedResponse\"]},Frame->True]", "A nonlinearity-induced marginal/conditional difference."},
      {"Verify lme4's grouped-binomial cbpp probability/weight encoding against the trials encoding:", "cbppWeighted=GeneralizedMixedEffectsModelFit[cbpp,{1,p2,p3,p4},{{1},herd},{p2,p3,p4,herd,size},ExponentialFamily->\"Binomial\",Trials->size]", "Reference beta = {-1.398343,-.991925,-1.128216,-1.579745}."},
      {"Add an observation-level random effect to absorb cbpp overdispersion:", "cbppOLRE=GeneralizedMixedEffectsModelFit[cbpp,{1,p2,p3,p4},{{{1},herd},{{1},observation}},{p2,p3,p4,herd,observation,size},ExponentialFamily->\"Binomial\",Trials->size]", "Reference variances = {.033841,.794005}; log likelihood = -87.319164."},
      {"Reproduce a release-sized fixture from the GLMMadaptive longitudinal logistic quadrature example:", "binaryFit=GeneralizedMixedEffectsModelFit[binaryData,{1,female,time,female time},{{1},id},{id,time,female},ExponentialFamily->\"Binomial\",LikelihoodApproximation->\"AdaptiveGaussHermite\",QuadratureOrder->5]", "The documented generator is retained at 30 subjects by 6 visits; lme4 reference beta = {-2.124380,-.291917,.205880,-.005519}."},
      {"Reproduce a release-sized fixture from the GLMMadaptive longitudinal Poisson example:", "poissonFit=GeneralizedMixedEffectsModelFit[poissonData,{1,female,time,female time},{{1},id},{id,time,female},ExponentialFamily->\"Poisson\",LikelihoodApproximation->\"AdaptiveGaussHermite\",QuadratureOrder->5]", "The documented generator is retained at 30 subjects by 6 visits; lme4 reference beta = {1.979780,.160476,.235651,-.048658}."},
      {"Fit the glmmTMB Salamanders habitat model with estimated NB2 dispersion:", "salamandersFit=GeneralizedMixedEffectsModelFit[salamanders,{1,minedno},{{1},site},{minedno,site},ExponentialFamily->\"NegativeBinomial2\",DispersionParameter->Automatic]", "Reference beta = {-1.474092,2.258173}, site variance = .275284, and NB2 size = .639048."},
      {"Contrast the NB2 result with the official Salamanders Poisson model:", "salamandersPoisson=GeneralizedMixedEffectsModelFit[salamanders,{1,minedno},{{1},site},{minedno,site},ExponentialFamily->\"Poisson\"]", "Comparing the paired fits shows why unmodelled overdispersion can change ecological inference."}}},
    {"Properties & Relations", {
      {"Verify the family parameterization:", "fit[{\"Family\",\"FamilyParameters\",\"LinkFunction\",\"Dispersion\"}]", "A family metadata Association."}}},
    {"Possible Issues", {
      {"Inspect separation, boundary variance, or a relaxed conditional-mode result:", "fit[{\"Converged\",\"SingularFit\",\"Warnings\",\"ConvergenceReport\"}]", "Diagnostics remain distinct and conditional-mode warnings remain visible."},
      {"Avoid an infeasible adaptive-quadrature tensor for a connected crossed design:", "GeneralizedMixedEffectsModelFit[crossedData,fixed,random,vars,LikelihoodApproximation->\"AdaptiveGaussHermite\",QuadratureOrder->9,MaxQuadraturePoints->200000]", "$Failed with a quadrature-budget message; use Laplace or simplify the random-effects component."},
      {"Distinguish fixed zero inflation from a fitted zero-part model:", "ZeroInflatedFamily[\"Poisson\",p]", "p is supplied as a fixed scalar. This constructor does not estimate a separate zero-inflation regression."}}},
    {"Neat Examples", {
      {"Animate conditional and population event probabilities across groups:", "ListAnimate[probabilityFrames]", "Partial pooling on the probability scale."}}}
  },
  "SeeAlso" -> {"MixedEffectsModelFit", "NonlinearMixedEffectsModelFit", "MixedEffectsFamily", "MixedEffectsModel"},
  "RelatedLinks" -> {"ZeroInflatedFamily", "HurdleFamily"},
  "Keywords" -> {"GLMM", "binomial mixed model", "Poisson mixed model", "negative binomial", "adaptive quadrature"}|>;

nonlinearSpec = <|
  "Name" -> "NonlinearMixedEffectsModelFit",
  "Summary" -> "fits nonlinear Gaussian mixed-effects models from Wolfram expressions",
  "Usage" -> {
    {"NonlinearMixedEffectsModelFit[data,model,starts,{randomParameters,group},vars]", "fits nonlinear parameters with grouped Gaussian variation."},
    {"NonlinearMixedEffectsModelFit[data,model,starts,{{random1,group1},{random2,group2},...},vars]", "fits crossed or nested nonlinear random effects."}},
  "Details" -> {
    "model is an ordinary Wolfram expression involving covariates and parameter symbols identified by starts.",
    "The model is y_i = f(x_i,beta,b_i) + epsilon_i. Random effects perturb named nonlinear parameters rather than adding directly to the response.",
    "Symbolic first and second derivatives are generated with D. The conditional Hessian includes the residual-times-second-derivative term, not only a Gauss-Newton approximation.",
    "model should be twice differentiable over the fitted parameter region. Nonsmooth constructs such as Abs, Clip, UnitStep, or branch points can make the symbolic Hessian discontinuous and should be replaced by a scientifically appropriate smooth formulation.",
    "The conditional-mode objective is pure: evaluating one outer parameter point does not depend on evaluation order or a cached mode from another point.",
    "Laplace and adaptive Gauss-Hermite integration include Gaussian normalization and residual-whitening determinants.",
    "Multiple random parameter blocks can be crossed, nested, correlated within a block, or independent across blocks.",
    "Weights, offsets, missing-row handling, residual correlations, and variance functions share their Gaussian linear semantics.",
    "Fixed-effect covariance is calculated from curvature of the optimized marginal objective.",
    "Good starting values and sensible parameter scaling remain important for nonlinear models; ConvergenceReport records the numerical evidence.",
    "Known-group prediction adds conditional parameter offsets. MarginalPredictedResponse integrates the nonlinear function over random effects.",
    "Long nonlinear fits report their current stage and objective-evaluation count in a temporary notebook panel unless ProgressReporting is False."},
  "Options" -> Join[{
    {"Method", "\"ML\"", "Use \"ML\", \"Laplace\", or \"AdaptiveGaussHermite\" as convenient method aliases."},
    {"LikelihoodApproximation", "\"Laplace\"", "Use \"Laplace\" or \"AdaptiveGaussHermite\"."},
    {"QuadratureOrder", "7", "Gauss-Hermite order per active independent component."},
    {"MaxQuadraturePoints", "200000", "Hard adaptive-quadrature grid limit."},
    {"InnerMaxIterations", "120", "Maximum conditional-mode iterations."},
    {"DegreesOfFreedomMethod", "\"Normal\"", "Nonlinear fixed effects use marginal-objective normal inference."}},
    residualOptions, nonlinearCommonOptions],
  "PropertyCategories" -> Join[commonProperties, {{"Nonlinear model", {
    {"\"ModelExpression\"", "Original nonlinear Wolfram expression."},
    {"\"ParameterSymbols\"", "Ordered nonlinear parameters."},
    {"\"ConditionalParameterValues\"", "Observation-level parameter values after random effects."}}}}],
  "ExampleSections" -> {
    {"Basic Examples", {
      {"Fit the Orange logistic growth model:", "fit=NonlinearMixedEffectsModelFit[orange,asym/(1+Exp[(xmid-age)/scal]),{asym->200.,xmid->725.,scal->350.},{{asym},tree},{age,tree}]", "MixedEffectsModel[NonlinearMixedModel, Laplace]"},
      {"Inspect nonlinear parameters and tree effects:", "fit[{\"FixedEffects\",\"RandomEffects\",\"RandomEffectCovariances\"}]", "A structured Association."}}},
    {"Scope", {
      {"Fit asymptotic Loblolly growth:", "fit=NonlinearMixedEffectsModelFit[data,asym+(r0-asym)Exp[-Exp[lrc]age],{asym->100.,r0->-8.,lrc->-3.},{{asym},seed},{age,seed}]", "An nlmer-style model without formula syntax."},
      {"Vary two correlated nonlinear parameters:", "fit=NonlinearMixedEffectsModelFit[data,asym(1-Exp[-rate time]),{asym->100.,rate->.4},{{asym,rate},subject},{time,subject}]", "A 2 by 2 random-parameter covariance."},
      {"Use nested nonlinear effects:", "fit=NonlinearMixedEffectsModelFit[data,asym(1-Exp[-rate time]),{asym->100.,rate->.4},{{{asym},site},{{asym},NestedGrouping[site,subject]}},{time,site,subject}]", "Site and subject-within-site parameter offsets."},
      {"Use AR(1) residual errors:", "fit=NonlinearMixedEffectsModelFit[data,model,starts,{{asym},subject},{time,subject},ResidualGrouping->subject,ResidualCovariate->time,ResidualCorrelation-><|\"Type\"->\"AR1\",\"Phi\"->Automatic|>]", "Random effects and serial residual correlation are estimated jointly."},
      {"Use a power variance function:", "fit=NonlinearMixedEffectsModelFit[data,model,starts,{{asym},subject},{time,subject},VarianceCovariate->time,VarianceFunction-><|\"Type\"->\"Power\",\"Power\"->Automatic|>]", "Heteroscedastic nonlinear fit."}}},
    {"Generalizations & Extensions", {
      {"Use adaptive quadrature for a small random-effect dimension:", "fit=NonlinearMixedEffectsModelFit[data,model,starts,{{asym},subject},{time,subject},LikelihoodApproximation->\"AdaptiveGaussHermite\",QuadratureOrder->9]", "Directly integrated nonlinear random effects."},
      {"Add a known baseline offset:", "fit=NonlinearMixedEffectsModelFit[data,model,starts,{{asym},subject},{time,subject,baseline},LinearOffsetFunction->baseline]", "The offset is added to the response mean."}}},
    {"Options", {
      {"Use multiple deterministic starts:", "fit=NonlinearMixedEffectsModelFit[data,model,starts,random,vars,OptimizationStarts->5]", "The smallest finite marginal objective is retained."},
      {"Increase conditional-mode work:", "fit=NonlinearMixedEffectsModelFit[data,model,starts,random,vars,InnerMaxIterations->250]", "Useful for strongly curved models."}}},
    {"Applications", {
      {"Plot population and tree-specific growth curves:", "Show[ListPlot[orangePoints],Plot[Evaluate@curves,{age,100,1600},PlotLegends->Automatic]]", "Partial pooling of nonlinear trajectories."},
      {"Fit the documented CO2 asymptotic-offset uptake curve:", "co2Fit=NonlinearMixedEffectsModelFit[co2,asym(1-Exp[-Exp[lrc](conc-c0)]),{asym->30.,lrc->-4.5,c0->52.},{{asym},plant},{plant,conc}]", "Reference fixed parameters = {32.506383,-4.641984,48.606460}."},
      {"Fit two-compartment Indometh pharmacokinetics with correlated amplitudes:", "indomethFit=NonlinearMixedEffectsModelFit[indometh,a1 Exp[-Exp[lrc1] time]+a2 Exp[-Exp[lrc2] time],{a1->3.,lrc1->1.,a2->.6,lrc2->-1.3},{{a1,a2},subject},{subject,time}]", "Reference fixed parameters = {2.781758,.937244,.662786,-1.021519}."},
      {"Fit the Muscle Michaelis-Menten response despite short uneven groups:", "muscleFit=NonlinearMixedEffectsModelFit[muscle,vm conc/(k+conc),{vm->37.,k->1.75},{{vm},strip},{strip,conc}]", "Reference fixed parameters = {38.002588,1.655135}."},
      {"Fit the Theophylline oral pharmacokinetic model with two random log-parameters:", "theophFit=NonlinearMixedEffectsModelFit[theoph,dose Exp[lke+lka-lcl](Exp[-Exp[lke] time]-Exp[-Exp[lka] time])/(Exp[lka]-Exp[lke]),{lke->-2.5,lka->.5,lcl->-3.},{{lka,lcl},subject},{subject,dose,time}]", "Reference fixed parameters = {-2.454720,.465734,-3.227234}."},
      {"Exercise a genuine zero-variance boundary with the DNase logistic model:", "dnaseFit=NonlinearMixedEffectsModelFit[dnase,asym/(1+Exp[(xmid-conc)/scal]),{asym->2.3,xmid->1.5,scal->.5},{{asym},run},{run,conc}]", "nlme estimates the Run variance at 1.60*10^-11; a singular fit is scientifically valid here."},
      {"Pool 50 individual ChickWeight growth curves:", "chickFit=NonlinearMixedEffectsModelFit[chick,asym/(1+Exp[(xmid-time)/scal]),{asym->250.,xmid->12.,scal->4.},{{asym},chick},{chick,time}]", "Reference fixed parameters = {297.959340,14.210442,7.115853}."}}},
    {"Properties & Relations", {
      {"Compare population, conditional, and marginal curves:", "fit[{\"PopulationPredictedResponse\",\"ConditionalPredictedResponse\",\"MarginalPredictedResponse\"}]", "Three distinct nonlinear prediction targets."}}},
    {"Possible Issues", {
      {"Diagnose weak parameter identification or a relaxed inner solve:", "fit[{\"FixedEffectCovariance\",\"ConvergenceReport\",\"Warnings\"}]", "Curvature, conditional-mode, and outer-optimization diagnostics."},
      {"Check a model for nonsmooth symbolic structure before fitting:", "FreeQ[model,Alternatives[Abs|Clip|UnitStep|Sign|Floor|Ceiling]]", "Use a twice-differentiable scientific model when symbolic second derivatives are required."},
      {"Keep adaptive quadrature within its explicit tensor budget:", "NonlinearMixedEffectsModelFit[data,model,starts,random,vars,LikelihoodApproximation->\"AdaptiveGaussHermite\",QuadratureOrder->9,MaxQuadraturePoints->200000]", "Large connected random-effect dimensions fail rather than silently reverting to Laplace."}}},
    {"Neat Examples", {
      {"Animate shrinkage of individual growth curves toward the population curve:", "ListAnimate[growthFrames]", "A nonlinear partial-pooling animation."}}}
  },
  "SeeAlso" -> {"MixedEffectsModelFit", "GeneralizedMixedEffectsModelFit", "MixedEffectsModel", "NestedGrouping"},
  "RelatedLinks" -> {"MixedEffectsModel", "NestedGrouping"},
  "Keywords" -> {"nonlinear mixed model", "nlmer", "growth curve", "Laplace", "adaptive quadrature"}|>;

modelSpec = <|
  "Name" -> "MixedEffectsModel",
  "Summary" -> "represents a fitted mixed-effects model",
  "Usage" -> {
    {"model[\"property\"]", "extracts one fitted-model property."},
    {"model[{\"property1\",\"property2\",...}]", "extracts an Association of properties."},
    {"model[x1,x2,...]", "predicts from positional variable values."},
    {"model[association]", "predicts from named variable values."}},
  "Details" -> {
    "MixedEffectsModel objects are returned by all three fitting functions and are not normally constructed directly.",
    "The compact summary box reports model class, approximation, observation count, grouping count, convergence, and singularity.",
    "IncludeRandomEffects controls conditional versus population prediction; NewGroupAction controls unseen levels.",
    "Property lists are stable Associations for one or many grouping structures; no output changes type solely because a second factor is added.",
    "Properties returns the complete supported property list."},
  "Options" -> {
    {"IncludeRandomEffects", "True", "Include known-level conditional random effects in prediction."},
    {"NewGroupAction", "\"Population\"", "Use zero random effect for an unseen level or use \"Fail\"."}},
  "PropertyCategories" -> commonProperties,
  "ExampleSections" -> {
    {"Basic Examples", {
      {"List all properties:", "fit[\"Properties\"]", "A list of property names."},
      {"Extract several properties:", "fit[{\"FixedEffects\",\"AIC\",\"Converged\"}]", "An Association."},
      {"Predict from an Association:", "fit[<|time->4,subject->\"S1\"|>]", "A numeric prediction."}}},
    {"Scope", {
      {"Request a population prediction for a known level:", "fit[<|time->4,subject->\"S1\"|>,IncludeRandomEffects->False]", "Random effects are omitted."},
      {"Reject an unseen group:", "fit[<|time->4,subject->\"new\"|>,NewGroupAction->\"Fail\"]", "$Failed with a message."}}},
    {"Properties & Relations", {
      {"Compare three response prediction targets:", "fit[{\"PopulationPredictedResponse\",\"ConditionalPredictedResponse\",\"MarginalPredictedResponse\"}]", "An Association of equal-length vectors."}}},
    {"Possible Issues", {
      {"Inspect unavailable properties explicitly:", "fit[\"NotAProperty\"]", "$Failed with MixedEffectsModel::prop."}}}
  },
  "SeeAlso" -> {"MixedEffectsModelFit", "GeneralizedMixedEffectsModelFit", "NonlinearMixedEffectsModelFit"},
  "RelatedLinks" -> {"MixedEffectsModelFit", "GeneralizedMixedEffectsModelFit",
    "NonlinearMixedEffectsModelFit"},
  "Keywords" -> {"fitted model", "prediction", "random effects"}|>;

familySpec = <|
  "Name" -> "MixedEffectsFamily",
  "Summary" -> "constructs validated response-family definitions for generalized mixed models",
  "Usage" -> {
    {"MixedEffectsFamily[]", "lists available core and advanced families."},
    {"MixedEffectsFamily[name]", "returns a validated family Association."},
    {"MixedEffectsFamily[association]", "sets family-specific size, precision, scale, or degrees-of-freedom parameters."}},
  "Details" -> {
    "A family definition contains normalized log density, support, variance, link, derivatives, mean semantics, simulation metadata, and dispersion parameterization.",
    "NegativeBinomial2 uses Size equal to glmmTMB theta and reciprocal to the common statsmodels alpha convention.",
    "ZeroInflatedFamily and HurdleFamily wrap supported count families and preserve normalized likelihoods.",
    "Invalid mixture probabilities, nonpositive dispersion parameters, and unsupported links return Failure rather than silently changing family."},
  "Options" -> {{"LinkFunction", "Automatic", "Use the documented family default or a supported explicit link."}},
  "PropertyCategories" -> {},
  "ExampleSections" -> {
    {"Basic Examples", {
      {"List families:", "MixedEffectsFamily[]", "Core and advanced family names."},
      {"Construct NB2:", "MixedEffectsFamily[<|\"Family\"->\"NegativeBinomial2\",\"Size\"->2.5|>]", "A validated family Association."},
      {"Construct a zero-inflated Poisson family:", "ZeroInflatedFamily[\"Poisson\",.2]", "A normalized mixture family."},
      {"Construct a negative-binomial hurdle family:", "HurdleFamily[<|\"Family\"->\"NegativeBinomial2\",\"Size\"->3.|>,.1]", "A zero-truncated positive-count family."}}},
    {"Properties & Relations", {
      {"Inspect parameter metadata:", "KeyTake[MixedEffectsFamily[<|\"Family\"->\"NegativeBinomial2\",\"Size\"->2.5|>],{\"Family\",\"Parameters\",\"WeightInterpretation\",\"OffsetScale\"}]", "Parameter conventions used during fitting."}}},
    {"Possible Issues", {
      {"Reject an invalid probability:", "ZeroInflatedFamily[\"Poisson\",1.2]", "Failure[InvalidZeroProbability,...]."}}}
  },
  "SeeAlso" -> {"GeneralizedMixedEffectsModelFit", "MixedEffectsModel"},
  "RelatedLinks" -> {"ZeroInflatedFamily", "HurdleFamily"},
  "Keywords" -> {"distribution family", "negative binomial", "zero inflation", "hurdle"}|>;

nestedSpec = <|
  "Name" -> "NestedGrouping",
  "Summary" -> "constructs an explicit composite grouping level",
  "Usage" -> {{"NestedGrouping[g1,g2,...]", "forms an ordered composite level from two or more grouping variables."}},
  "Details" -> {
    "NestedGrouping is inert until row values are substituted.",
    "To model classrooms nested within schools, include a school random structure and a NestedGrouping[school,classroom] structure.",
    "Argument order is significant and every constituent value must be supplied during prediction."},
  "Options" -> {}, "PropertyCategories" -> {},
  "ExampleSections" -> {
    {"Basic Examples", {{"Fit subjects nested within sites:", "fit=MixedEffectsModelFit[data,{1,time},{{{1},site},{{1},NestedGrouping[site,subject]}},{time,site,subject}]", "Two nested covariance components."}}},
    {"Scope", {{"Inspect composite levels:", "fit[\"GroupLevelsByFactor\"]", "NestedGrouping[siteValue,subjectValue] keys."}}},
    {"Properties & Relations", {{"Crossed factors use the factor directly rather than NestedGrouping:", "MixedEffectsModelFit[data,{1,x},{{{1},subject},{{1},item}},{x,subject,item}]", "Crossed subject and item effects."}}}
  },
  "SeeAlso" -> {"MixedEffectsModelFit", "GeneralizedMixedEffectsModelFit", "NonlinearMixedEffectsModelFit"},
  "RelatedLinks" -> {"MixedEffectsModelFit", "NonlinearMixedEffectsModelFit"},
  "Keywords" -> {"nesting", "hierarchical grouping", "multilevel"}|>;

pages = {linearSpec, generalizedSpec, nonlinearSpec, modelSpec, familySpec, nestedSpec};
Scan[Function[spec, Put[functionPage[spec],
  FileNameJoin[{symbolDirectory, spec["Name"] <> ".nb"}]]], pages];

guideRow[name_String, description_String] := Cell[TextData[{
  ButtonBox[name, BaseStyle -> "Link",
    ButtonData -> ("paclet:MMAMixedEffects/ref/" <> name)],
  " \[LongDash] " <> description}], "GuideText"];

guide = Notebook[{
  Cell[CellGroupData[{
    Cell["MMA MixedEffects", "GuideTitle"],
    Cell["Native Gaussian, generalized, and nonlinear mixed-effects modeling with ordinary Wolfram expressions, structured random and residual effects, small-sample inference, progress reporting, and property-driven fitted-model objects.", "GuideAbstract"]}, Open]],
  Cell[CellGroupData[{
    Cell["Fit models", "GuideFunctionsSection"],
    guideRow["MixedEffectsModelFit", "fit Gaussian ML or REML models with crossed or nested random effects, residual correlation, and heteroscedasticity."],
    guideRow["GeneralizedMixedEffectsModelFit", "fit GLMMs using Laplace or adaptive Gauss-Hermite quadrature and a broad response-family library."],
    guideRow["NonlinearMixedEffectsModelFit", "fit nonlinear mixed models from symbolically differentiated Wolfram expressions."]}, Open]],
  Cell[CellGroupData[{
    Cell["Model structure", "GuideFunctionsSection"],
    guideRow["NestedGrouping", "construct explicit composite grouping levels for multilevel designs."],
    guideRow["MixedEffectsFamily", "construct validated core, negative-binomial, beta, lognormal, Student-t, zero-inflated, and hurdle families."]}, Open]],
  Cell[CellGroupData[{
    Cell["Fitted results", "GuideFunctionsSection"],
    guideRow["MixedEffectsModel", "extract estimates, covariance components, predictions, residuals, likelihood criteria, inference, and convergence diagnostics."]}, Open]],
  Cell[CellGroupData[{
    Cell["Workflow", "GuideFunctionsSection"],
    Cell["Specify fixed bases as ordinary expressions; add one or more random structures; fit; inspect convergence and singularity separately; select population, conditional, or marginal prediction; then validate residual and covariance assumptions.", "GuideText"],
    Cell["Long fits can expose ProgressReporting, EvaluationMonitor, and StepMonitor without starting parallel kernels. R and Python are optional external validation tools, never runtime dependencies.", "GuideText"]}, Open]],
  Cell[CellGroupData[{
    Cell["Metadata", "MetadataSection"],
    Cell[TextData[{"New in: ", Cell["1.0", "HistoryData", CellTags -> "New"],
      " | Modified in: ", Cell["1.2.4", "HistoryData", CellTags -> "Modified"],
      " | Obsolete in: ", Cell[" ", "HistoryData", CellTags -> "Obsolete"]}],
      "History"],
    Cell[CellGroupData[{Cell["Categorization", "CategorizationSection"],
      Cell["Guide", "Categorization", CellLabel -> "Entity Type"],
      Cell["MMAMixedEffects", "Categorization", CellLabel -> "Paclet Name"],
      Cell["MMAMixedEffects`", "Categorization", CellLabel -> "Context"],
      Cell["MMAMixedEffects/guide/MMAMixedEffects", "Categorization",
        CellLabel -> "URI"]}, Closed]],
    Cell[CellGroupData[{Cell["Keywords", "KeywordsSection"],
      Cell["mixed effects, hierarchical models, GLMM, nonlinear mixed models, partial pooling", "Keywords"]}, Closed]]}, Open]]
}, WindowTitle -> "MMA MixedEffects", Saveable -> True,
  TaggingRules -> <|"Paclet" -> "MMAMixedEffects"|>, CellContext -> "Global`",
  StyleDefinitions -> FrontEnd`FileName[{"Wolfram"}, "GuidePageStylesExt.nb",
    CharacterEncoding -> "UTF-8"]];
Put[guide, FileNameJoin[{guideDirectory, "MMAMixedEffects.nb"}]];

Print["Documentation pages written to ", englishRoot];
Print["Reference page count: ", Length[FileNames["*.nb", symbolDirectory]]];

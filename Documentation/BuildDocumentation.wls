(* Build Wolfram-style reference pages and guide for MMAMixedEffects.

   Every example on a page is evaluated here, in order, with the paclet
   loaded from this source tree; the page stores the input together with the
   output and messages it actually produced.  The examples themselves are in
   DocumentationExamples.wl.  The build fails (exit code 1) when an example
   issues an unexpected message, returns a failure, leaves a fit unconverged,
   when a documented option or default does not match Options[...], or when a
   documented property is not available.

   Usage: wolframscript -file Documentation/BuildDocumentation.wls [verbose] [PageName ...]
   Without arguments all pages and the guide are rebuilt. *)

documentationRoot = DirectoryName[ExpandFileName[$InputFileName]];
englishRoot = FileNameJoin[{documentationRoot, "English"}];
symbolDirectory = FileNameJoin[{englishRoot, "ReferencePages", "Symbols"}];
guideDirectory = FileNameJoin[{englishRoot, "Guides"}];
Scan[If[!DirectoryQ[#], CreateDirectory[#, CreateIntermediateDirectories -> True]] &,
  {symbolDirectory, guideDirectory}];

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

(* ---- evaluated examples ------------------------------------------------ *)

docContext = "MMAMixedEffectsDocumentation`";
docProblems = {}; docInputCount = 0; docFitCount = 0; docPage = "";
docVerbose = MemberQ[$ScriptCommandLine, "verbose"];
docMessageFile = FileNameJoin[{$TemporaryDirectory,
  "MMAMixedEffects-documentation-messages-" <> ToString[$ProcessID] <> ".txt"}];

SetAttributes[inDocContext, HoldAll];
inDocContext[body_] := Block[{$Context = docContext,
  $ContextPath = {docContext, "MMAMixedEffects`", "System`"}}, body];

docProblem[label_, kind_String, detail_: ""] := AppendTo[docProblems,
  <|"Page" -> docPage, "Example" -> label, "Problem" -> kind, "Detail" -> detail|>];

(* ToBoxes writes machine numbers with a trailing number mark (10.`), which
   an Input cell would display literally.  Remove the bare mark; the number
   read back from the cell is the same machine number. *)
plainNumberBoxes[boxes_] := boxes /. token_String /;
    StringMatchQ[token, RegularExpression["[0-9]*\\.?[0-9]*`(\\*\\^-?[0-9]+)?"]] &&
      StringLength[token] > 1 :> StringReplace[token, "`" -> ""];

heldInputBoxes[HoldComplete[expression_]] :=
  plainNumberBoxes[inDocContext[ToBoxes[Defer[expression], StandardForm]]];

(* Evaluate one held input.  Messages are captured as text exactly as the
   kernel prints them.  An input ending in a semicolon is evaluated without
   its trailing Null so that an assigned fit can still be inspected. *)
evaluateHeld[held_HoldComplete] := Module[{stream, result, names, text},
  stream = OpenWrite[docMessageFile, PageWidth -> Infinity];
  Block[{$Messages = {stream}, $MessageList = {}},
    result = inDocContext[Replace[held, {
      HoldComplete[CompoundExpression[first__, Null]] :> CompoundExpression[first],
      HoldComplete[only_] :> only}]];
    names = $MessageList];
  Close[stream];
  text = Replace[Quiet[ReadString[docMessageFile]], Except[_String] -> ""];
  <|"Result" -> result, "MessageNames" -> names,
    "MessageLines" -> Select[StringTrim /@ StringSplit[text, "\n"], # =!= "" &],
    "Silent" -> MatchQ[held, HoldComplete[CompoundExpression[__, Null]]]|>];

docFittingHeads = MMAMixedEffects`MixedEffectsModelFit |
  MMAMixedEffects`GeneralizedMixedEffectsModelFit |
  MMAMixedEffects`NonlinearMixedEffectsModelFit;

evaluatedCells[held_HoldComplete, expectations_List, label_String] := Module[
  {evaluation, result, outputBoxes, cells, messageExpected, failureExpected},
  If[docVerbose, Print["  ", docPage, " | ", StringTake[label, UpTo[90]]]];
  evaluation = evaluateHeld[held];
  docInputCount++;
  result = evaluation["Result"];
  messageExpected = MemberQ[expectations, "Message"];
  failureExpected = messageExpected || MemberQ[expectations, "Failure"];
  If[evaluation["MessageNames"] =!= {} && !messageExpected,
    docProblem[label, "unexpected message",
      StringRiffle[evaluation["MessageLines"], " | "]]];
  If[evaluation["MessageNames"] === {} && messageExpected,
    docProblem[label, "expected a message, none was issued"]];
  If[!failureExpected && !FreeQ[
      result /. _MMAMixedEffects`MixedEffectsModel -> Null,
      $Failed | _Failure | _Missing],
    docProblem[label, "result contains a failure or a missing value"]];
  If[MemberQ[expectations, "Failure"] && FreeQ[result, $Failed | _Failure],
    docProblem[label, "expected a failure value"]];
  If[!FreeQ[result /. _MMAMixedEffects`MixedEffectsModel -> Null,
      docFittingHeads[___]],
    docProblem[label, "unevaluated fitting call"]];
  If[Head[result] === MMAMixedEffects`MixedEffectsModel,
    docFitCount++;
    If[!TrueQ[result["Converged"]], docProblem[label, "fit did not converge"]]];
  cells = {Cell[BoxData[heldInputBoxes[held]], "Input"]};
  cells = Join[cells, Cell[#, "Message", "MSG", GeneratedCell -> True,
      CellAutoOverwrite -> True] & /@ evaluation["MessageLines"]];
  If[!evaluation["Silent"] && result =!= Null,
    outputBoxes = inDocContext[ToBoxes[result, StandardForm]];
    If[ByteCount[outputBoxes] > 600000,
      docProblem[label, "output is too large for a reference page",
        ToString[ByteCount[outputBoxes]]]];
    AppendTo[cells, Cell[BoxData[outputBoxes], "Output", GeneratedCell -> True,
      CellAutoOverwrite -> True]]];
  If[Length[cells] == 1, First[cells], Cell[CellGroupData[cells, Open]]]
];

(* An example is {caption, input | {inputs...}, expectations...}; the
   expectations apply to its last input. *)
exampleCells[examples_List] := Flatten@MapIndexed[Function[{example, index},
  Module[{inputs = Flatten[{example[[2]]}], expectations = Drop[example, 2]},
    Join[{Cell[example[[1]], "ExampleText"]},
      MapIndexed[Function[{held, position},
        evaluatedCells[held, If[First[position] == Length[inputs], expectations, {}],
          example[[1]]]], inputs],
      If[First[index] < Length[examples], {Cell["", "ExampleDelimiter"]}, {}]]
  ]], examples];

initializationCells[inputs_List] := Map[Function[held,
  Module[{evaluation = evaluateHeld[held]},
    If[evaluation["MessageNames"] =!= {},
      docProblem["Examples Initialization", "unexpected message",
        StringRiffle[evaluation["MessageLines"], " | "]]];
    Cell[BoxData[heldInputBoxes[held]], "ExampleInitialization"]]], inputs];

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
    " | Modified in: ", Cell["1.2.5", "HistoryData", CellTags -> "Modified"],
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
PacletDirectoryLoad[packageRoot];
Needs["MMAMixedEffects`"];
docExamples = inDocContext[Get[FileNameJoin[{documentationRoot,
  "DocumentationExamples.wl"}]]];
If[!AssociationQ[docExamples],
  Print["DOCUMENTATION BUILD: DocumentationExamples.wl did not return an Association"];
  Exit[2]];

(* Documented options must exist with the documented default, and every
   option of the symbol must be documented. *)
auditOptions[name_String, rows_List] := Module[
  {actual = Association[Options[Symbol["MMAMixedEffects`" <> name]]], key, documented},
  Scan[Function[row,
    key = ToExpression[row[[1]]]; documented = ToExpression[row[[2]]];
    Which[
      !KeyExistsQ[actual, key],
        docProblem["option table", "documented option does not exist", row[[1]]],
      actual[key] =!= documented &&
          !(NumericQ[actual[key]] && NumericQ[documented] && actual[key] == documented),
        docProblem["option table", "documented default differs from Options",
          row[[1]] <> " is " <> ToString[actual[key], InputForm]]]], rows];
  Scan[docProblem["option table", "option is not documented", ToString[#]] &,
    Complement[Keys[actual], ToExpression /@ rows[[All, 1]]]]];

(* Every documented property must be available from a fit of this page. *)
auditProperties[categories_List, HoldComplete[fit_]] := Module[
  {model = inDocContext[fit], value},
  If[Head[model] =!= MMAMixedEffects`MixedEffectsModel,
    docProblem["property table", "audit fit is not a fitted model"]; Return[Null]];
  Scan[Function[row,
    value = Quiet[model[ToExpression[row[[1]]]]];
    If[value === $Failed || MissingQ[value] || FailureQ[value],
      docProblem["property table", "documented property is not available",
        row[[1]]]]], Join @@ categories[[All, 2]]]];

functionPage[spec_Association] := Module[
  {name = spec["Name"], summary = spec["Summary"], content, categories,
   examples, initialization, primary, extended, optionContent, objectGroup},
  docPage = name;
  Quiet[inDocContext[ClearAll[Evaluate[docContext <> "*"]]]];
  examples = Lookup[docExamples, name, <||>];
  categories = Flatten[Map[Function[category,
    {notesCell[category[[1]]], propertyTable[category[[2]]]}],
    Lookup[spec, "PropertyCategories", {}]]];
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
  (* Evaluation order is the reading order of the page. *)
  initialization = initializationCells[Lookup[examples, "Initialization", {}]];
  primary = primaryExamplesGroup[Lookup[examples, "Basic", {}]];
  extended = extendedExamplesGroup[Lookup[examples, "Sections", {}]];
  auditOptions[name, Lookup[spec, "Options", {}]];
  If[KeyExistsQ[examples, "AuditFit"],
    auditProperties[Lookup[spec, "PropertyCategories", {}], examples["AuditFit"]]];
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
      Cell[CellGroupData[Join[{Cell["Examples Initialization",
        "ExamplesInitializationSection"]}, initialization], Open]],
      primary, extended}];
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
  {"MaxIterations", "600", text_String} :> {"MaxIterations", "500", text},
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
  {"Random effects", {
    {"\"RandomEffects\"", "Conditional modes grouped by random-effect structure."},
    {"\"RandomEffectCovariances\"", "Association of estimated covariance matrices."},
    {"\"RandomEffectStandardDeviations\"", "Standard deviations of the random effects."},
    {"\"VarianceComponents\"", "Random-effect covariances together with the residual variance or dispersion."}}},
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

gaussianResidualProperties = {"Residual model", {
  {"\"ResidualVariance\"", "Residual variance."},
  {"\"ResidualStandardDeviation\"", "Residual standard deviation."}}};

familyProperties = {"Response family", {
  {"\"Family\"", "Name of the response family."},
  {"\"LinkFunction\"", "Name of the link function."},
  {"\"Dispersion\"", "Dispersion parameter of the family."},
  {"\"FamilyParameters\"", "Estimated or fixed family-specific parameters, such as a negative binomial size."}}};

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
    "Converged, SingularFit, and optimizer termination are distinct diagnostics. SingularFit is True when a diagonal element of the relative Cholesky factor of a random-effect covariance is at most 10^-4, the tolerance used by lme4.",
    "Each example on this page was evaluated when the documentation was built; its data are generated by the inputs shown, so the examples do not depend on external files."},
  "Options" -> Join[{
    {"Method", "\"REML\"", "Use \"REML\" or \"ML\"."},
    {"DegreesOfFreedomMethod", "\"Normal\"", "Use \"Normal\", \"Satterthwaite\", or \"KenwardRoger\" fixed-effect inference."}},
    residualOptions, commonOptions],
  "PropertyCategories" -> Join[commonProperties, {{"Residual model",
    Append[Last[gaussianResidualProperties], {"\"ResidualParameterEstimates\"", "Estimated residual-correlation and variance-function parameters."}]}}],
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
    "MaxQuadraturePoints prevents an unexpectedly large tensor grid: a fit that would exceed it issues a message and returns $Failed, and the requested approximation is never silently replaced.",
    "For crossed designs, one connected random-effects component can contain many latent coefficients. AdaptiveGaussHermite then requires QuadratureOrder raised to that component dimension, so Laplace is normally the practical choice and MaxQuadraturePoints fails explicitly before an infeasible grid is built.",
    "PopulationPredictedResponse sets random effects to zero; ConditionalPredictedResponse uses conditional modes; MarginalPredictedResponse integrates response-scale means over random effects.",
    "FixedEffectCovariance is derived from the integrated marginal objective when a stable marginal Hessian is available.",
    "Dispersion, zero-inflation, and hurdle parameters are reported in FamilyParameters.",
    "The primary dispersion, size, or precision parameter of a family is estimated unless DispersionParameter gives a value. A value stored in a MixedEffectsFamily specification does not hold it fixed during a fit.",
    "The families beyond the five core families differentiate their log density numerically and are markedly slower than the core families; OptimizationStarts -> 1 shortens such fits.",
    "The Gaussian family with estimated dispersion is intended for checking; MixedEffectsModelFit is the reliable and much faster way to fit Gaussian responses.",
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
  "PropertyCategories" -> Join[commonProperties, {familyProperties}],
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
    "Weights, offsets, missing-row handling, residual correlations, and variance functions share their Gaussian linear semantics, with one difference: residual-correlation and variance-function parameters must be given as numbers. They are not estimated in nonlinear fits, and Automatic issues a message.",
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
  "PropertyCategories" -> Join[commonProperties, {gaussianResidualProperties, {"Nonlinear model", {
    {"\"ModelExpression\"", "Original nonlinear Wolfram expression."},
    {"\"ParameterSymbols\"", "Ordered nonlinear parameters."},
    {"\"ConditionalParameterValues\"", "Observation-level parameter values after random effects."}}}}],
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
    {"model[x1,x2,...,opts]", "predicts with the given prediction options."},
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
    "In GeneralizedMixedEffectsModelFit the primary parameter of a family, such as Size, is estimated unless the option DispersionParameter gives its value.",
    "ZeroInflatedFamily and HurdleFamily wrap supported count families and preserve normalized likelihoods.",
    "Invalid mixture probabilities, nonpositive dispersion parameters, and unsupported links return Failure rather than silently changing family."},
  "Options" -> {{"LinkFunction", "Automatic", "Use the documented family default or a supported explicit link."}},
  "PropertyCategories" -> {},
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
  "SeeAlso" -> {"MixedEffectsModelFit", "GeneralizedMixedEffectsModelFit", "NonlinearMixedEffectsModelFit"},
  "RelatedLinks" -> {"MixedEffectsModelFit", "NonlinearMixedEffectsModelFit"},
  "Keywords" -> {"nesting", "hierarchical grouping", "multilevel"}|>;

pages = {linearSpec, generalizedSpec, nonlinearSpec, modelSpec, familySpec, nestedSpec};
requestedPages = Intersection[Rest[$ScriptCommandLine], Lookup[pages, "Name"]];
selectedPages = If[requestedPages === {}, pages,
  Select[pages, MemberQ[requestedPages, #["Name"]] &]];
Scan[Function[spec, Module[{before = docInputCount, started = AbsoluteTime[]},
    Put[functionPage[spec], FileNameJoin[{symbolDirectory, spec["Name"] <> ".nb"}]];
    Print[spec["Name"], ": ", docInputCount - before, " inputs evaluated in ",
      Round[AbsoluteTime[] - started], " s"]]], selectedPages];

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
      " | Modified in: ", Cell["1.2.5", "HistoryData", CellTags -> "Modified"],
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
Print["Inputs evaluated: ", docInputCount, "   fitted models displayed: ", docFitCount];
Scan[Print["  PROBLEM  ", #["Page"], " | ", #["Problem"], " | ",
    StringTake[#["Example"], UpTo[70]], " | ", StringTake[ToString[#["Detail"]], UpTo[300]]] &,
  docProblems];
Print[If[docProblems === {}, "DOCUMENTATION BUILD: PASS", "DOCUMENTATION BUILD: FAIL (" <>
  ToString[Length[docProblems]] <> " problems)"]];
(* No Exit on success: Release/BuildFinalArtifacts.wls continues in this kernel. *)
If[docProblems =!= {}, Exit[1]];

(* Build a separate, evaluated follow-up post. The original Community notebook
   is intentionally not modified. *)

communityDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[communityDirectory];
validationDirectory = FileNameJoin[{packageRoot, "Validation"}];
dataFile = FileNameJoin[{validationDirectory, "Data", "treatment-time-iid.csv"}];
outNotebook = FileNameJoin[{communityDirectory,
  "MMAMixedEffectsTreatmentTimeFollowUp.nb"}];
outPDF = FileNameJoin[{communityDirectory,
  "MMAMixedEffectsTreatmentTimeFollowUp.pdf"}];

Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[time, treatment, patient];
data = Rest@validationReadCSV[dataFile];
naiveX = N@({1., #[[1]], #[[2]], #[[1]] #[[2]]} & /@ data);
naiveResponse = N@data[[All, 4]];
naiveBeta = LeastSquares[naiveX, naiveResponse];
naiveResiduals = naiveResponse - naiveX.naiveBeta;
naiveResidualVariance = Total[naiveResiduals^2]/
  (Length[naiveResponse] - Length[naiveBeta]);
naiveCovariance = naiveResidualVariance Inverse[Transpose[naiveX].naiveX];
fit = MixedEffectsModelFit[
  data, {1, time, treatment, time treatment}, {{1}, patient},
  {time, treatment, patient}, Method -> "REML",
  OptimizationStarts -> 1, OptimizationMethod -> "QuasiNewton",
  MaxIterations -> 240, ProgressReporting -> False];

If[Head[fit] =!= MixedEffectsModel || !TrueQ[fit["Converged"]],
  Print["The validated treatment-by-time fit did not converge."];
  Exit[2]
];

parameterValues[value_] := If[AssociationQ[value], Values[value], value];
mixedBeta = N@parameterValues@fit["FixedEffects"];
mixedCovariance = N@fit["FixedEffectCovariance"];

validationSummary = Quiet@Check[Import[
  FileNameJoin[{validationDirectory, "treatment-time-summary.json"}],
  "RawJSON"], $Failed];
If[!AssociationQ[validationSummary] ||
    Lookup[validationSummary, "passed", 0] =!= 2 ||
    Lookup[validationSummary, "inference_passed", 0] =!= 4 ||
    Lookup[validationSummary, "failed", {"missing"}] =!= {} ||
    Lookup[validationSummary, "inference_failed", {"missing"}] =!= {} ||
    Lookup[validationSummary, "data_md5", ""] =!=
      IntegerString[FileHash[dataFile, "MD5"], 16, 32],
  Print["The live R/Python/Wolfram comparison gate has not passed."];
  Exit[3]
];
crossLibraryPassCount = Lookup[validationSummary, "passed"];
smallSamplePassCount = Lookup[validationSummary, "inference_passed"];

wolframInferenceRows = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory,
    "treatment-time-inference-wolfram.csv"}]];
krFinal = SelectFirst[wolframInferenceRows,
  #["Method"] === "KenwardRoger" && #["Parameter"] === "FinalVisit" &];
krInteraction = SelectFirst[wolframInferenceRows,
  #["Method"] === "KenwardRoger" && #["Parameter"] === "Interaction" &];
sensitivityRows = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, "treatment-time-sensitivity.csv"}]];
If[Length[sensitivityRows] =!= 3 ||
    !And @@ (TrueQ[#["Converged"]] & /@ sensitivityRows),
  Print["The treatment-by-time sensitivity fits have not passed."];
  Exit[4]
];

contrast[visit_] := {0., 0., 1., N[visit]};
contrastSummary[beta_, covariance_, visit_] := Module[{c, estimate, se},
  c = contrast[visit];
  estimate = c.beta;
  se = Sqrt[c.covariance.c];
  <|"Visit" -> visit, "Estimate" -> estimate, "SE" -> se,
    "Lower" -> estimate - 1.96 se, "Upper" -> estimate + 1.96 se,
    "PValue" -> 2. (1. - CDF[NormalDistribution[], Abs[estimate/se]])|>
];
naiveContrasts = contrastSummary[naiveBeta, naiveCovariance, #] & /@ Range[0, 5];
mixedContrasts = contrastSummary[mixedBeta, mixedCovariance, #] & /@ Range[0, 5];
naiveFinal = Last[naiveContrasts];
mixedFinal = Last[mixedContrasts];

communityBlue = RGBColor[.153, .51, .64];
controlColor = RGBColor[.12, .47, .72];
treatmentColor = RGBColor[.90, .32, .16];
mixedColor = RGBColor[.10, .50, .76];
naiveColor = RGBColor[.90, .31, .14];
labelStyle = Directive[FontFamily -> "Source Sans Pro", FontSize -> 17,
  GrayLevel[.08]];
tickStyle = Directive[FontFamily -> "Source Sans Pro", FontSize -> 14,
  GrayLevel[.15]];

styleDefinitions = Notebook[{
  Cell[StyleData[StyleDefinitions -> "Default.nb"]],
  Cell[StyleData["Title"], FontFamily -> "Roboto Condensed", FontSize -> 38,
    FontColor -> communityBlue, CellMargins -> {{0, 3}, {18, 5}}],
  Cell[StyleData["Subtitle"], FontFamily -> "Roboto Condensed", FontSize -> 17,
    FontColor -> GrayLevel[.28], CellMargins -> {{0, 3}, {3, 12}}],
  Cell[StyleData["Section"], FontFamily -> "Roboto Condensed", FontSize -> 28,
    FontColor -> communityBlue, CellMargins -> {{0, 3}, {12, 15}}],
  Cell[StyleData["Subsection"], FontFamily -> "Roboto Condensed", FontSize -> 20,
    FontColor -> communityBlue, CellMargins -> {{16, 3}, {8, 9}}],
  Cell[StyleData["Text"], FontFamily -> "Source Sans Pro", FontSize -> 14,
    CellMargins -> {{0, 10}, {7, 8}}, LineSpacing -> {1.14, 0}],
  Cell[StyleData["Input"], FontFamily -> "Source Sans Pro", FontSize -> 13,
    CellMargins -> {{42, 3}, {4, 4}}, Background -> RGBColor[.97, .985, 1.]],
  Cell[StyleData["Output"], FontFamily -> "Source Sans Pro", FontSize -> 13,
    CellMargins -> {{42, 3}, {4, 7}}]
}, Visible -> False, StyleDefinitions -> "PrivateStylesheetFormatting.nb"];

bold[text_] := StyleBox[text, FontWeight -> Bold];
italic[text_] := StyleBox[text, FontSlant -> Italic];
mono[text_] := StyleBox[text, FontFamily -> "Source Code Pro"];
hyperlink[label_, url_] := ButtonBox[label, BaseStyle -> "Hyperlink",
  ButtonData -> {URL[url], None}];
plainNumber[value_, digits_: 4] :=
  StringTrim@ToString[NumberForm[value, {Infinity, digits}], OutputForm];
scientificNumber[value_?NumericQ] := Module[{exponent, mantissa},
  exponent = Floor[Log[10., Abs[N[value]]]];
  mantissa = ToString[NumberForm[N[value]/10.^exponent, {3, 2}], OutputForm];
  mantissa <> " x 10^" <> ToString[exponent]
];
paragraph[items_] := Cell[TextData[items], "Text"];
section[text_] := Cell[text, "Section"];
subsection[text_] := Cell[text, "Subsection"];
codeBoxes[content_String] := Module[{held},
  held = Quiet@Check[ToExpression["(" <> content <> "\n)", InputForm,
    HoldComplete], $Failed];
  If[held === $Failed, ToBoxes[content, StandardForm],
    held /. HoldComplete[expression_] :> ToBoxes[Defer[expression], StandardForm]]
];
code[content_String] := Cell[BoxData[codeBoxes[content]], "Input"];
output[expression_] := Cell[BoxData[ToBoxes[expression]], "Output",
  ShowCellLabel -> False, TextAlignment -> Center];
equation[boxes_] := Cell[BoxData[FormBox[boxes, TraditionalForm]],
  "DisplayFormula", CellMargins -> {{85, 55}, {8, 8}}];
caption[text_] := Cell[text, "Text", FontSlant -> Italic, FontSize -> 11,
  FontColor -> GrayLevel[.36], CellMargins -> {{65, 65}, {2, 12}}];

groups = Values@GroupBy[data, #[[3]] &];
trajectoryPlot = Show[
  ListLinePlot[(#[[All, {1, 4}]]) & /@ groups,
    PlotStyle -> (Directive[If[#[[1, 2]] == 0, controlColor, treatmentColor],
        Opacity[.28], AbsoluteThickness[1.2]] & /@ groups),
    PlotMarkers -> {Automatic, 3}],
  Plot[Evaluate@{
      mixedBeta[[1]] + mixedBeta[[2]] x,
      mixedBeta[[1]] + mixedBeta[[2]] x + mixedBeta[[3]] + mixedBeta[[4]] x},
    {x, 0, 5}, PlotStyle -> {Directive[controlColor, Thick],
      Directive[treatmentColor, Thick]}],
  Frame -> True, FrameLabel -> {"visit", "response"},
  LabelStyle -> labelStyle, FrameTicksStyle -> tickStyle,
  FrameTicks -> {{Table[{y, y}, {y, 6, 16, 2}], None},
    {Table[{x, x}, {x, 0, 5}], None}},
  Epilog -> Inset[Framed[Row[{
      Style["blue", controlColor, Bold], " control   ",
      Style["orange", treatmentColor, Bold], " treatment"}],
    Background -> White, FrameStyle -> LightGray], Scaled[{.25, .90}]],
  ImagePadding -> {{70, 18}, {54, 18}},
  PlotRange -> {{-.2, 5.2}, {5.5, 16.8}}, PlotTheme -> "Scientific",
  ImageSize -> 720];

contrastPlot = Graphics[{
  {GrayLevel[.55], Dashed, Line[{{-.25, 0}, {5.25, 0}}]},
  Table[With[{row = naiveContrasts[[visit + 1]], x = visit - .07},
    {naiveColor, AbsoluteThickness[2],
      Line[{{x, row["Lower"]}, {x, row["Upper"]}}],
      PointSize[.015], Point[{x, row["Estimate"]}]}], {visit, 0, 5}],
  Table[With[{row = mixedContrasts[[visit + 1]], x = visit + .07},
    {mixedColor, AbsoluteThickness[2.5],
      Line[{{x, row["Lower"]}, {x, row["Upper"]}}],
      PointSize[.017], Point[{x, row["Estimate"]}]}], {visit, 0, 5}],
  Inset[Framed[Row[{Style["orange", naiveColor, Bold], " independent rows   ",
      Style["blue", mixedColor, Bold], " patient mixed model"}],
    Background -> White, FrameStyle -> LightGray], Scaled[{.36, .90}]]
}, Frame -> True,
  FrameLabel -> {"visit", "estimated treatment difference"},
  PlotLabel -> Style["Estimated treatment difference with 95% interval",
    FontFamily -> "Source Sans Pro", FontSize -> 17, GrayLevel[.08]],
  LabelStyle -> labelStyle, FrameTicksStyle -> tickStyle,
  FrameTicks -> {{Table[{y, y}, {y, -1, 3}], None},
    {Table[{x, x}, {x, 0, 5}], None}},
  ImagePadding -> {{82, 18}, {54, 18}},
  PlotRange -> {{-.3, 5.3}, {-1.95, 3.45}}, ImageSize -> 720];

decisionGrid = Grid[{
  {Style["analysis and inference", Bold], Style["visit-5 estimate", Bold],
    Style["SE", Bold], Style["95% interval", Bold], Style["p-value", Bold]},
  {"independent rows, normal Wald",
    NumberForm[naiveFinal["Estimate"], {7, 4}],
    NumberForm[naiveFinal["SE"], {7, 4}],
    Row[{NumberForm[naiveFinal["Lower"], {7, 3}], ", ",
      NumberForm[naiveFinal["Upper"], {7, 3}]}],
    NumberForm[naiveFinal["PValue"], {6, 4}]},
  {"patient random intercept, normal Wald",
    NumberForm[mixedFinal["Estimate"], {7, 4}],
    NumberForm[mixedFinal["SE"], {7, 4}],
    Row[{NumberForm[mixedFinal["Lower"], {7, 3}], ", ",
      NumberForm[mixedFinal["Upper"], {7, 3}]}],
    NumberForm[mixedFinal["PValue"], {6, 4}]},
  {"patient random intercept, Kenward-Roger",
    NumberForm[krFinal["Estimate"], {7, 4}],
    NumberForm[krFinal["SE"], {7, 4}],
    Row[{NumberForm[krFinal["Lower"], {7, 3}], ", ",
      NumberForm[krFinal["Upper"], {7, 3}]}],
    NumberForm[krFinal["PValue"], {6, 4}]}
}, Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.91, .94, .97], White,
    RGBColor[.93, .97, 1.], White}}, BaseStyle -> {FontSize -> 13},
  Spacings -> {.85, .75}];

interactionGrid = Grid[{
  {Style["estimand", Bold], Style["estimate", Bold], Style["SE", Bold],
    Style["df", Bold], Style["95% interval", Bold], Style["p-value", Bold]},
  {"time x treatment slope", NumberForm[krInteraction["Estimate"], {7, 4}],
    NumberForm[krInteraction["SE"], {7, 4}],
    NumberForm[krInteraction["DF"], {7, 2}],
    Row[{NumberForm[krInteraction["Lower"], {7, 3}], ", ",
      NumberForm[krInteraction["Upper"], {7, 3}]}],
    scientificNumber[krInteraction["PValue"]]}
}, Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.91, .94, .97], White}},
  BaseStyle -> {FontSize -> 13}, Spacings -> {.85, .75}];

sensitivityGrid = Grid[Prepend[
  ({#["Model"], NumberForm[#["FinalVisitContrast"], {7, 4}],
      NumberForm[#["FinalVisitSE"], {7, 4}],
      NumberForm[#["ResidualVariance"], {7, 4}],
      If[TrueQ[#["Converged"]], "PASS", "FAIL"],
      If[TrueQ[#["SingularFit"]], "yes", "no"]} &) /@ sensitivityRows,
  {"sensitivity model", "visit-5 estimate", "SE", "residual variance",
    "converged", "singular"}], Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.91, .94, .97], White}},
  BaseStyle -> {FontFamily -> "Source Sans Pro", FontSize -> 12},
  Spacings -> {.72, .68}];

referenceRows = Join[
  validationRowsAsAssociations@validationReadCSV[
    FileNameJoin[{validationDirectory, "treatment-time-wolfram.csv"}]],
  validationRowsAsAssociations@validationReadCSV[
    FileNameJoin[{validationDirectory, "treatment-time-r.csv"}]],
  validationRowsAsAssociations@validationReadCSV[
    FileNameJoin[{validationDirectory, "treatment-time-python.csv"}]]
];
validationGrid = Grid[Prepend[
  ({#Implementation <> " " <> ToString[#ImplementationVersion],
      NumberForm[#FixedTreatmentTime, {8, 6}],
      NumberForm[#RandomInterceptVariance, {8, 6}],
      NumberForm[#ResidualVariance, {8, 6}],
      NumberForm[#LogLikelihood, {10, 6}],
      NumberForm[#FinalVisitSE, {8, 6}],
      If[TrueQ[#Converged], "PASS", "FAIL"]} &) /@ referenceRows,
  {"implementation", "time x treatment", "patient variance",
    "residual variance", "log likelihood", "visit-5 SE", "status"}],
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.91, .94, .97], White}},
  BaseStyle -> {FontFamily -> "Source Sans Pro", FontSize -> 12},
  Spacings -> {.65, .65}];

fitSummary = <|
  "FixedEffects" -> fit["FixedEffects"],
  "RandomEffectCovariances" -> fit["RandomEffectCovariances"],
  "ResidualVariance" -> fit["ResidualVariance"],
  "Converged" -> fit["Converged"]
|>;

cells = {
  Cell["When treatment changes with time", "Title"],
  Cell["A short MMAMixedEffects follow-up: an interaction, IID residuals, and independent validation", "Subtitle"],
  Cell["Marco Thiel - MMAMixedEffects 1.2.4 - evaluated 7 August 2026",
    "Subsubtitle", FontSlant -> Italic, FontColor -> GrayLevel[.42]],

  paragraph[{bold["A reader made a good suggestion."],
    " In the ", hyperlink["original MMAMixedEffects post",
      "https://github.com/mthiel74/MMAMixedEffects/blob/main/Community/MMAMixedEffectsCommunityPost.nb"],
    ", treatment shifted the entire trajectory by a constant amount and the reproducible residual term followed a deterministic sine pattern. This separate follow-up makes the longitudinal assumptions more transparent: treatment changes the slope over time, patient random intercepts create repeated-measure dependence, and the observation-level residuals are seeded IID Gaussian draws."}],
  paragraph[{bold["Run this notebook from the repository checkout."],
    " The first cell deliberately loads the local source used to generate these results. It does not install an older online paclet or require R or Python for ordinary package use."}],
  code["repoRoot = DirectoryName[NotebookDirectory[]];\nGet[FileNameJoin[{repoRoot, \"Kernel\", \"PublicAPI.wl\"}]];\nClearAll[time, treatment, patient];"],
  output[trajectoryPlot],
  caption["Thin lines are the 24 synthetic patients. Thick lines are the fitted population trajectories. The treatment contrast grows with visit rather than remaining constant."],

  section["1. The revised data-generating model"],
  equation[RowBox[{SubscriptBox["y", "ij"], "=", SubscriptBox["\[Beta]", "0"], "+",
    RowBox[{SubscriptBox["\[Beta]", "1"], SubscriptBox["t", "j"]}], "+",
    RowBox[{SubscriptBox["\[Beta]", "2"], SubscriptBox["T", "i"]}], "+",
    RowBox[{SubscriptBox["\[Beta]", "3"], SubscriptBox["t", "j"],
      SubscriptBox["T", "i"]}], "+", SubscriptBox["b", "i"], "+",
    SubscriptBox["\[Epsilon]", "ij"]}]],
  equation[RowBox[{SubscriptBox["b", "i"], "~",
    RowBox[{"N", "(", RowBox[{"0", ",", SuperscriptBox["\[Tau]", "2"]}], ")"}],
    ",", "  ", SubscriptBox["\[Epsilon]", "ij"], "~",
    RowBox[{"N", "(", RowBox[{"0", ",", SuperscriptBox["\[Sigma]", "2"]}], ")"}],
    ",", "  IID"}]],
  paragraph[{"The residuals are independent conditional on the patient effect. Marginally, two observations from the same patient remain correlated because both contain ", italic["b"], ". Thus IID residuals do not mean independent repeated measurements."}],
  code["BlockRandom[\n  SeedRandom[6, Method -> \"MersenneTwister\"];\n  patientIntercepts = RandomVariate[NormalDistribution[0., 2.2], 24];\n  iidErrors = RandomVariate[NormalDistribution[0., .55], {24, 6}];\n];\n\npatientData = Flatten[Table[With[{tr = Boole[OddQ[i]]},\n  Table[{N[t], tr, \"P\" <> IntegerString[i, 10, 2],\n    N[10. + .35 t - .20 tr + .30 tr t +\n      patientIntercepts[[i]] + iidErrors[[i, t + 1]]]},\n    {t, 0, 5}]], {i, 24}], 1];"],

  section["2. The interaction is an ordinary Wolfram expression"],
  code["fit = MixedEffectsModelFit[\n  patientData,\n  {1, time, treatment, time treatment},\n  {{1}, patient},\n  {time, treatment, patient},\n  Method -> \"REML\"\n];\n\nfit[{\"FixedEffects\", \"RandomEffectCovariances\",\n  \"ResidualVariance\", \"Converged\"}]"],
  output[fitSummary],
  paragraph[{"The estimated interaction is ",
    mono[plainNumber[mixedBeta[[4]]]],
    " response units per visit. It answers whether the two trajectories change at different rates. It is not itself the treatment difference at a particular visit. The table reports the Kenward-Roger small-sample result, independently matched to R's lmerTest/pbkrtest implementation."}],
  output[interactionGrid],

  subsection["Visit-specific estimands"],
  equation[RowBox[{"\[CapitalDelta]", "(", "t", ")", "=", SubscriptBox["\[Beta]", "2"],
    "+", RowBox[{"t", SubscriptBox["\[Beta]", "3"]}], "=",
    RowBox[{"c", "(", "t", ")", OverscriptBox["\[Beta]", "^"]}]}]],
  code["c[t_] := {0., 0., 1., t};\ndelta[t_] := c[t].Values[fit[\"FixedEffects\"]];\nse[t_] := Sqrt[c[t].fit[\"FixedEffectCovariance\"].c[t]];"],
  output[contrastPlot],
  caption["Both analyses estimate the same balanced-design mean trajectory. Their uncertainty differs because only the mixed model recognises 24 patients assigned at patient level rather than 144 independent experimental units."],

  section["3. The clinical question is a contrast, not one coefficient"],
  paragraph[{"For this illustration, define the final-visit treatment difference before looking at the fit. At visit 5 its estimate is 1.428. The invalid row-independent calculation reports p=0.013; the patient model reports p=0.074 with a normal Wald reference and p=0.087 with Kenward-Roger degrees of freedom. The interaction estimate is 0.305 (SE 0.057, 95% interval 0.193 to 0.417; p=3.58 x 10^-7). These are not contradictory results: one asks whether slopes differ, while the other asks whether the groups differ at a specified visit."}],
  output[decisionGrid],
  paragraph[{bold["Practical lesson."],
    " In a real protocol, pre-specify the visit or contrast that represents the clinical estimand. In this synthetic example, visit 5 is an explicitly defined illustrative estimand, not a claim of protocol pre-specification. Do not interpret the treatment main effect as an overall treatment effect when an interaction is present: here it is the treatment contrast at time zero."}],

  section["4. Checked independently in R and Python"],
  paragraph[{"The exact CSV generated above was refitted with current R ",
    mono["lme4::lmer"], " and Python's ", mono["MixedLM"],
    ". No reference result was copied into the Wolfram fitting function. The gate records the data MD5 and runtime/library versions, then checks all four fixed effects, the complete 4 by 4 fixed-effect covariance matrix, both variance components, the REML log likelihood, the interaction interval and p-value, and all six visit-specific contrasts and standard errors. A second gate checks Satterthwaite and Kenward-Roger estimates, standard errors, degrees of freedom, intervals, and p-values against R."}],
  output[validationGrid],
  paragraph[{"All ", mono[ToString[crossLibraryPassCount]],
    " model comparisons and all ", mono[ToString[smallSamplePassCount]],
    " small-sample inference comparisons pass. The pass counts above are read from the comparison output; they are not hard-coded notebook claims."}],

  section["5. From this demonstration to a trial analysis"],
  paragraph[{bold["The first two sensitivity checks are evaluated, not just recommended."],
    " The final-visit conclusion is shown under a patient random slope and under categorical visit indicators with treatment-by-visit interactions. All three native fits converge without a singularity warning."}],
  output[sensitivityGrid],
  paragraph[{bold["Use categorical visit unless a linear trajectory is scientifically justified."],
    " Here the linear data-generating mechanism is known because the data are synthetic, so the linear model is the primary demonstration. A conventional trial MMRM often includes treatment, categorical visit, treatment-by-visit, and relevant baseline terms, with a pre-specified within-patient covariance. The compact random-intercept and random-slope analyses above are longitudinal LMMs; they should not be relabelled as a residual-only regulatory MMRM."}],
  paragraph[{bold["Check covariance sensitivity."],
    " The random-slope row is one such check. Depending on the design, defensible alternatives may also include AR(1), compound symmetry, or unstructured residual covariance. Choose them from the design and a pre-specified analysis plan, not by searching for the smallest p-value."}],
  paragraph[{bold["Handle inference and missingness explicitly."],
    " The tables above now use explicit normal-Wald and Kenward-Roger labels. A trial report should also state confidence intervals, convergence and singularity diagnostics, missing-row handling, and the assumption under which incomplete outcomes are analysed."}],
  paragraph[{bold["Separate three questions."],
    " The interaction, each visit-specific contrast, and a global treatment hypothesis are different estimands. A useful report states which one drives the decision and why."}],

  section["6. Reproduce the check"],
  paragraph[{"Clone or download the ", hyperlink["public repository",
      "https://github.com/mthiel74/MMAMixedEffects"],
    " and open this notebook inside its Community folder. The package itself has no R, Python, API, or network dependency. Those programs are used only to repeat the independent validation."}],
  code["repoRoot = DirectoryName[NotebookDirectory[]];\nvalidationDir = FileNameJoin[{repoRoot, \"Validation\"}];\npythonCandidates = DeleteDuplicates@Select[{\n  Environment[\"MMAMIXEDEFFECTS_PYTHON\"],\n  FileNameJoin[{$HomeDirectory, \"anaconda3\", \"bin\", \"python3\"}],\n  FindExecutable[\"python3\"], FindExecutable[\"python\"]}, StringQ];\nscientificPython = SelectFirst[pythonCandidates,\n  RunProcess[{#, \"-c\", \"import numpy,pandas,scipy,statsmodels\"}][\"ExitCode\"] == 0 &,\n  Missing[\"NoScientificPython\"]];"],
  code["rRun = RunProcess[{FindExecutable[\"Rscript\"],\n  FileNameJoin[{validationDir, \"RunTreatmentTimeRReference.R\"}]}];\npythonRun = RunProcess[{scientificPython,\n  FileNameJoin[{validationDir, \"RunTreatmentTimePythonReference.py\"}]}];\nwlRun = RunProcess[{FindExecutable[\"wolframscript\"], \"-file\",\n  FileNameJoin[{validationDir, \"RunTreatmentTimeWolframReference.wls\"}]}];\ngateRun = RunProcess[{scientificPython,\n  FileNameJoin[{validationDir, \"CompareTreatmentTimeReferences.py\"}]}];\n<|\"R\" -> rRun[\"ExitCode\"], \"Python\" -> pythonRun[\"ExitCode\"],\n  \"Wolfram\" -> wlRun[\"ExitCode\"], \"Gate\" -> gateRun[\"ExitCode\"]|>" ]
};

notebook = Notebook[cells,
  WindowTitle -> "Treatment by time in MMAMixedEffects",
  WindowSize -> {1180, 880}, Saveable -> True,
  StyleDefinitions -> styleDefinitions,
  TaggingRules -> <|"WolframCommunityPost" -> True,
    "MMAMixedEffectsVersion" -> "1.2.4",
    "EvaluationStatus" -> "Evaluated",
    "OriginalCommunityNotebookModified" -> False,
    "CrossLibraryComparisonsPassed" -> crossLibraryPassCount,
    "SmallSampleComparisonsPassed" -> smallSamplePassCount|>];

Put[notebook, outNotebook];
Get[FileNameJoin[{communityDirectory, "TreatmentTimePDFExport.wl"}]];
pdfResult = Quiet@Check[exportTreatmentTimePDF[notebook, outPDF], $Failed];
If[pdfResult === $Failed || !FileExistsQ[outPDF] || FileByteCount[outPDF] < 1000,
  Print["PDF export failed: " <> outPDF]; Exit[5]];
Print["NOTEBOOK=" <> outNotebook];
Print["PDF=" <> outPDF];
Print["NOTEBOOK_BYTES=" <> ToString[FileByteCount[outNotebook]]];
Print["PDF_BYTES=" <> ToString[FileByteCount[outPDF]]];
Exit[0];

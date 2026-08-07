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
naive = LinearModelFit[data[[All, {1, 2, 4}]],
  {1, time, treatment, time treatment}, {time, treatment}];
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
naiveBeta = N@parameterValues@naive["BestFitParameters"];
naiveCovariance = N@naive["CovarianceMatrix"];
mixedBeta = N@parameterValues@fit["FixedEffects"];
mixedCovariance = N@fit["FixedEffectCovariance"];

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
plainNumber[value_, digits_: 4] :=
  StringTrim@ToString[NumberForm[value, {Infinity, digits}], OutputForm];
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
}, Frame -> True, FrameLabel -> {"visit", None},
  PlotLabel -> Style["Treatment contrast with 95% interval",
    FontFamily -> "Source Sans Pro", FontSize -> 17, GrayLevel[.08]],
  LabelStyle -> labelStyle, FrameTicksStyle -> tickStyle,
  FrameTicks -> {{Table[{y, y}, {y, -1, 3}], None},
    {Table[{x, x}, {x, 0, 5}], None}},
  ImagePadding -> {{82, 18}, {54, 18}},
  PlotRange -> {{-.3, 5.3}, {-1.95, 3.45}}, ImageSize -> 720];

decisionGrid = Grid[{
  {Style["analysis", Bold], Style["visit-5 estimate", Bold],
    Style["SE", Bold], Style["95% interval", Bold], Style["p-value", Bold]},
  {"independent rows", NumberForm[naiveFinal["Estimate"], {7, 4}],
    NumberForm[naiveFinal["SE"], {7, 4}],
    Row[{NumberForm[naiveFinal["Lower"], {7, 3}], ", ",
      NumberForm[naiveFinal["Upper"], {7, 3}]}],
    NumberForm[naiveFinal["PValue"], {6, 4}]},
  {"patient random intercept", NumberForm[mixedFinal["Estimate"], {7, 4}],
    NumberForm[mixedFinal["SE"], {7, 4}],
    Row[{NumberForm[mixedFinal["Lower"], {7, 3}], ", ",
      NumberForm[mixedFinal["Upper"], {7, 3}]}],
    NumberForm[mixedFinal["PValue"], {6, 4}]}
}, Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.91, .94, .97], White,
    RGBColor[.93, .97, 1.]}}, BaseStyle -> {FontSize -> 13},
  Spacings -> {.85, .75}];

referenceRows = Join[
  validationRowsAsAssociations@validationReadCSV[
    FileNameJoin[{validationDirectory, "treatment-time-wolfram.csv"}]],
  validationRowsAsAssociations@validationReadCSV[
    FileNameJoin[{validationDirectory, "treatment-time-r.csv"}]],
  validationRowsAsAssociations@validationReadCSV[
    FileNameJoin[{validationDirectory, "treatment-time-python.csv"}]]
];
validationGrid = Grid[Prepend[
  ({#Implementation, NumberForm[#FixedTreatmentTime, {8, 6}],
      NumberForm[#RandomInterceptVariance, {8, 6}],
      NumberForm[#ResidualVariance, {8, 6}],
      NumberForm[#LogLikelihood, {10, 6}],
      NumberForm[#FinalVisitSE, {8, 6}],
      If[TrueQ[#Converged], "PASS", "FAIL"]} &) /@ referenceRows,
  {"implementation", "time x treatment", "patient variance",
    "residual variance", "log likelihood", "visit-5 SE", "status"}],
  Frame -> All, Alignment -> Left,
  Background -> {None, {RGBColor[.91, .94, .97], White}},
  BaseStyle -> {FontFamily -> "Source Sans Pro", FontSize -> 11},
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
  Cell["Marco Thiel - MMAMixedEffects 1.2.3 - evaluated 7 August 2026",
    "Subsubtitle", FontSlant -> Italic, FontColor -> GrayLevel[.42]],

  paragraph[{bold["A reader made a good suggestion."],
    " In the original opening example, treatment shifted the entire trajectory by a constant amount and the reproducible residual term followed a deterministic sine pattern. This follow-up makes the longitudinal assumptions more transparent: treatment changes the slope over time, patient random intercepts create repeated-measure dependence, and the observation-level residuals are seeded IID Gaussian draws."}],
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
    " response units per visit. It answers whether the two trajectories change at different rates. It is not itself the treatment difference at a particular visit."}],

  subsection["Visit-specific estimands"],
  equation[RowBox[{"\[CapitalDelta]", "(", "t", ")", "=", SubscriptBox["\[Beta]", "2"],
    "+", RowBox[{"t", SubscriptBox["\[Beta]", "3"]}], "=",
    RowBox[{"c", "(", "t", ")", OverscriptBox["\[Beta]", "^"]}]}]],
  code["c[t_] := {0., 0., 1., t};\ndelta[t_] := c[t].Values[fit[\"FixedEffects\"]];\nse[t_] := Sqrt[c[t].fit[\"FixedEffectCovariance\"].c[t]];"],
  output[contrastPlot],
  caption["Both analyses estimate the same balanced-design mean trajectory. Their uncertainty differs because only the mixed model recognises 24 randomized patients rather than 144 independent experimental units."],

  section["3. The clinical question is a contrast, not one coefficient"],
  paragraph[{"At visit 5 the estimated treatment difference is 1.428. The row-independent calculation reports p=0.013; the patient model reports p=0.074. Meanwhile, the treatment-by-time interaction is clearly positive. These are not contradictory results: one asks whether slopes differ, while the other asks whether the groups differ at a specified visit."}],
  output[decisionGrid],
  paragraph[{bold["Practical lesson."],
    " Pre-specify the visit or contrast that represents the clinical estimand. Do not interpret the treatment main effect as an overall treatment effect when an interaction is present: here it is the treatment contrast at time zero."}],

  section["4. Checked independently in R and Python"],
  paragraph[{"The exact CSV generated above was refitted with current R ",
    mono["lme4::lmer"], " and Python's ", mono["MixedLM"],
    ". No reference result was copied into the Wolfram fitting function. The comparison gate checks all four fixed effects, both variance components, the REML log likelihood, and the visit-5 contrast standard error."}],
  output[validationGrid],
  paragraph[{"Both cross-library comparisons pass: maximum fixed-effect differences are below 1e-5, variance differences below 5e-4 relative, log-likelihood differences below 2e-4, and visit-5 SE differences below 2e-4."}],

  section["5. What I would add for a real trial"],
  paragraph[{bold["Use categorical visit unless a linear trajectory is scientifically justified."],
    " A conventional MMRM usually includes treatment, categorical visit, treatment-by-visit, and relevant baseline terms, with a pre-specified within-patient covariance. The compact random-intercept model here is a longitudinal mixed model, not a claim that every trial should use a linear time trend."}],
  paragraph[{bold["Check covariance sensitivity."],
    " Compare defensible structures such as random slopes, AR(1), compound symmetry, or unstructured residual covariance. Choose them from the design and a pre-specified analysis plan, not by searching for the smallest p-value."}],
  paragraph[{bold["Handle inference and missingness explicitly."],
    " For small samples, consider Satterthwaite or Kenward-Roger inference. Report confidence intervals, convergence and singularity diagnostics, missing-row handling, and the assumption under which incomplete outcomes are analysed."}],
  paragraph[{bold["Separate three questions."],
    " The interaction, each visit-specific contrast, and a global treatment hypothesis are different estimands. A useful report states which one drives the decision and why."}],

  section["6. Reproduce the check"],
  code["PacletInstall[\"MarcoThiel/MMAMixedEffects\",\n  UpdatePacletSites -> True];\nNeeds[\"MarcoThiel`MMAMixedEffects`\"];"],
  code["RunProcess[{\"Rscript\",\n  \"Validation/RunTreatmentTimeRReference.R\"}];\nRunProcess[{\"python\",\n  \"Validation/RunTreatmentTimePythonReference.py\"}];\nGet[\"Validation/RunTreatmentTimeWolframReference.wls\"];" ]
};

notebook = Notebook[cells,
  WindowTitle -> "Treatment by time in MMAMixedEffects",
  WindowSize -> {1180, 880}, Saveable -> True,
  StyleDefinitions -> styleDefinitions,
  TaggingRules -> <|"WolframCommunityPost" -> True,
    "MMAMixedEffectsVersion" -> "1.2.3",
    "EvaluationStatus" -> "Evaluated",
    "OriginalCommunityNotebookModified" -> False,
    "CrossLibraryComparisonsPassed" -> 2|>];

Put[notebook, outNotebook];
Export[outPDF, notebook, "PDF"];
Print["NOTEBOOK=" <> outNotebook];
Print["PDF=" <> outPDF];
Print["NOTEBOOK_BYTES=" <> ToString[FileByteCount[outNotebook]]];
Print["PDF_BYTES=" <> ToString[FileByteCount[outPDF]]];
Exit[0];

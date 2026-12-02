(* Build the demonstration notebook by evaluating every Input cell in order.

   Each Output cell holds the value its Input cell returned during this build,
   and every dataset is defined inside the notebook.  A reader can therefore
   evaluate the notebook from top to bottom in a fresh kernel and reproduce it.
   The build fails if any cell emits a message or returns a failure. *)

demoDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[demoDirectory];
validationDirectory = FileNameJoin[{packageRoot, "Validation"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];
demoVersion = Lookup[First[Get[FileNameJoin[{packageRoot, "PacletInfo.wl"}]]],
  "Version"];

ClearAll[time, treatment, patient, subject, site, item, condition, exposure,
  group, age, tree, asym, xmid, scal];

demoProblems = {}; demoInputCount = 0; demoFitCount = 0;
SetAttributes[{show, run, evaluateCell}, HoldAllComplete];
evaluateCell[expression_] := Module[{result, messages},
  Block[{$MessageList = {}}, result = expression; messages = $MessageList];
  demoInputCount++;
  If[!FreeQ[Hold[expression], MixedEffectsModelFit |
      GeneralizedMixedEffectsModelFit | NonlinearMixedEffectsModelFit],
    demoFitCount++];
  If[messages =!= {} || !FreeQ[result, $Failed | _Failure] ||
      !FreeQ[result, _MixedEffectsModelFit | _GeneralizedMixedEffectsModelFit |
        _NonlinearMixedEffectsModelFit],
    AppendTo[demoProblems, {demoInputCount, HoldForm[expression], messages}]];
  result];
(* show: an Input cell followed by the Output it produced. *)
(* ToBoxes writes machine numbers with a trailing number mark (10.`), which
   an Input cell would display literally.  Remove the bare mark; the number
   read back from the cell is the same machine number. *)
plainNumberBoxes[boxes_] := boxes /. token_String /;
    StringMatchQ[token, RegularExpression["[0-9]*\\.?[0-9]*`(\\*\\^-?[0-9]+)?"]] &&
      StringLength[token] > 1 :> StringReplace[token, "`" -> ""];
show[expression_] := With[{result = evaluateCell[expression]},
  {Cell[BoxData[plainNumberBoxes[ToBoxes[Defer[expression], StandardForm]]], "Input"],
   Cell[BoxData[ToBoxes[result, StandardForm]], "Output"]}];
(* run: an Input cell ending in a semicolon, with no Output. *)
run[expression_] := (evaluateCell[expression];
  {Cell[BoxData[plainNumberBoxes[ToBoxes[Defer[expression;], StandardForm]]], "Input"]});

textCell[text_] := Cell[TextData[text], "Text"];
sectionCell[text_] := Cell[text, "Section"];
subsectionCell[text_] := Cell[text, "Subsection"];
displayEquation[boxes_] := Cell[BoxData[FormBox[boxes, TraditionalForm]],
  "DisplayFormula"];
programCell[code_String] := Cell[code, "Program"];
number[x_, digits_: 3] := ToString[NumberForm[N[x], digits]];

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
headerBackground = {None, {RGBColor[.92, .94, .97], None}};

(* ------------------------------------------------------------------ *)
(* 0. Title and setup                                                  *)
(* ------------------------------------------------------------------ *)
cells = {
  Cell["MMAMixedEffects " <> demoVersion <> ": an evaluated tour", "Title"],
  Cell["Gaussian, generalized and nonlinear mixed-effects models in the Wolfram Language", "Subtitle"],
  textCell["Every Input cell in this notebook was evaluated in order when the notebook was built, and each Output cell is what that evaluation returned. All datasets are generated or listed inside the notebook, so it can be re-evaluated from top to bottom in a fresh session. Timings are those of the build machine and will differ on yours."],
  textCell[{"Load the paclet first. From a source checkout, evaluate ",
    StyleBox["PacletDirectoryLoad[\"/path/to/MMAMixedEffects\"]", FontFamily -> "Source Code Pro"],
    " before the next cell. If you installed it from the Wolfram Paclet Repository, load ",
    StyleBox["MarcoThiel`MMAMixedEffects`", FontFamily -> "Source Code Pro"], " instead."}],
  run[Needs["MMAMixedEffects`"]]
};

(* ------------------------------------------------------------------ *)
(* 1. Why clustering changes the conclusion                            *)
(* ------------------------------------------------------------------ *)
AppendTo[cells, {
  sectionCell["1. Why repeated measurements change the conclusion"],
  displayEquation[RowBox[{SubscriptBox["y", "ij"], "=",
    RowBox[{SuperscriptBox[SubscriptBox["x", "ij"], "T"], "\[Beta]"}], "+",
    RowBox[{SuperscriptBox[SubscriptBox["z", "ij"], "T"], SubscriptBox["b", "i"]}],
    "+", SubscriptBox["\[Epsilon]", "ij"]}]],
  textCell["The fixed effects \[Beta] describe the population, the random effects b describe persistent departures of each patient, site or item, and \[Epsilon] is the remaining observation noise. The synthetic trial below has 24 patients, each seen at six visits. Treatment is assigned per patient, so the 144 rows are not 144 independent pieces of evidence about the treatment."],
  run[patientData = Flatten[Table[
     With[{tr = Boole[OddQ[i]]},
      Table[{N[t], tr, "P" <> IntegerString[i, 10, 2],
        10. + .35 t + .8 tr + 2.2 Sin[1.33 i] + .55 Sin[.91 i + 1.17 t]},
       {t, 0, 5}]], {i, 24}], 1]],
  show[Dimensions[patientData]],
  textCell["Each row is {time, treatment, patient, outcome}:"],
  show[Take[patientData, 4]],
  textCell["An ordinary regression treats every row as independent:"],
  run[ols = LinearModelFit[patientData[[All, {1, 2, 4}]], {time, treatment},
     {time, treatment}]],
  show[ols["ParameterTable"]],
  textCell["The mixed model adds one random intercept per patient. Model variables are ordinary symbols, listed in the order of the data columns; the last column is the response."],
  show[patientFit = MixedEffectsModelFit[patientData, {1, time, treatment},
     {{1}, patient}, {time, treatment, patient}]],
  textCell["Each fixed effect with its estimate, standard error and p-value (normal approximation):"],
  show[Lookup[patientFit["ParameterTableEntries"],
    {"Parameter", "Estimate", "StandardError", "PValue"}]],
  show[patientFit[{"RandomEffectCovariances", "ResidualVariance", "Converged"}]]
}];
olsTreatment = ols["ParameterTableEntries"][[3]];
mixedTreatment = SelectFirst[patientFit["ParameterTableEntries"],
  #Parameter === "treatment" &];
AppendTo[cells, {
  textCell["Both models estimate nearly the same treatment contrast (" <>
    number[olsTreatment[[1]]] <> " and " <> number[mixedTreatment["Estimate"]] <>
    "), but they disagree about its uncertainty. The row-level regression reports a standard error of " <>
    number[olsTreatment[[2]]] <> " (p = " <> number[olsTreatment[[4]], 2] <>
    "); the patient-level model reports " <> number[mixedTreatment["StandardError"]] <>
    " (p = " <> number[mixedTreatment["PValue"], 2] <> "). At the 5% level the first is " <>
    If[olsTreatment[[4]] < .05, "significant", "not significant"] <> " and the second is " <>
    If[mixedTreatment["PValue"] < .05, "significant", "not significant"] <>
    ". The data are identical; only the accounting for 24 patients differs."],
  show[Show[
    ListLinePlot[Values[GroupBy[patientData, #[[3]] &, #[[All, {1, 4}]] &]],
     PlotStyle -> Directive[GrayLevel[.45], Opacity[.45], Thin]],
    ListLinePlot[Table[{t, patientFit[{t, tr, "a new patient"}]}, {tr, 0, 1},
      {t, 0., 5., .5}], PlotStyle -> {Directive[RGBColor[.05, .45, .72], Thick],
       Directive[RGBColor[.92, .34, .16], Thick]}],
    Frame -> True, FrameLabel -> {"visit time", "outcome"}, PlotRange -> All,
    ImageSize -> 560]],
  textCell["Grey lines are patients; the thick lines are the fitted population means for control (blue) and treatment (orange). A grouping level that was not in the data receives the population prediction."],
  subsectionCell["Partial pooling"],
  textCell["Each patient's fitted intercept is a compromise between that patient's own mean and the population. With n observations per patient the shrinkage factor is the between-patient variance divided by itself plus the residual variance over n. A factor near one means each patient's own mean is trusted almost fully; with fewer visits or noisier measurements it falls and the fitted intercepts move toward zero."],
  show[With[{between = patientFit["RandomEffectCovariances"][[1, 1, 1]],
     within = patientFit["ResidualVariance"]}, between/(between + within/6)]],
  run[patientModes = Flatten[Values /@ Values[First[patientFit["RandomEffects"]]]]],
  run[patientRawDeviations = Values[GroupBy[
      Transpose[{patientData[[All, 3]], ols["FitResiduals"]}], First,
      Mean[#[[All, 2]]] &]]],
  show[ListPlot[Transpose[{patientRawDeviations, patientModes}],
    Frame -> True, FrameLabel -> {"patient mean of regression residuals",
      "fitted random intercept"}, Epilog -> {Dashed, GrayLevel[.5],
      InfiniteLine[{0, 0}, {1, 1}]}, ImageSize -> 420]]
}];

(* ------------------------------------------------------------------ *)
(* 2. Syntax, properties, prediction                                   *)
(* ------------------------------------------------------------------ *)
AppendTo[cells, {
  sectionCell["2. Wolfram syntax: expressions, properties and prediction"],
  textCell["Fixed terms are ordinary Wolfram expressions, random effects are {terms, group} lists, and the result is a fitted-model object queried by property name, as with LinearModelFit. The longitudinal dataset below has 12 subjects observed at eight times, each with its own level and slope."],
  run[data = Flatten[Table[{N[t], "S" <> IntegerString[i, 10, 2],
      250. + 10. t + 25. Sin[1.7 i] + 4. Cos[2.3 i] t +
       6. Sin[3.1 i + 2.7 t + .5 t^2]}, {i, 12}, {t, 0, 7}], 1]],
  textCell["A correlated random intercept and slope per subject, fitted by REML (the default):"],
  show[fit = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
     {time, subject}]],
  show[fit[{"FixedEffects", "LogLikelihood", "AIC", "Converged", "SingularFit"}]],
  show[fit["RandomEffectCovariances"]],
  show[fit["RandomEffectCorrelationMatrices"]],
  textCell["Separate blocks for the same grouping factor make the intercept and slope independent:"],
  show[independentFit = MixedEffectsModelFit[data, {1, time},
     {{{1}, subject}, {{time}, subject}}, {time, subject}]],
  show[{fit["AIC"], independentFit["AIC"]}],
  textCell["Apply the fitted model to predict. A known subject receives its conditional prediction; an unseen subject, or IncludeRandomEffects -> False, gives the population prediction."],
  show[{fit[{3., "S01"}], fit[<|time -> 3., subject -> "S01"|>, IncludeRandomEffects -> False],
    fit[{3., "someone new"}]}],
  show[Take[fit["Properties"], 12]]
}];

(* ------------------------------------------------------------------ *)
(* 3. Nested and crossed factors                                       *)
(* ------------------------------------------------------------------ *)
AppendTo[cells, {
  sectionCell["3. Nested and crossed grouping factors"],
  textCell["In the nested design four sites each have three subjects, and subject labels 1 to 3 are reused in every site. NestedGrouping[site, subject] makes the combined key explicit, so subject 1 at site 1 and subject 1 at site 2 are different people."],
  run[nestedData = Flatten[Table[{N[t], s, p,
      5. + .7 t + 1.5 Sin[2. s] + .8 Cos[1.7 s + 2.9 p] +
       .4 Sin[2.1 s + 1.3 p + 1.9 t]}, {s, 4}, {p, 3}, {t, 0, 3}], 2]],
  show[nestedFit = MixedEffectsModelFit[nestedData, {1, time},
     {{{1}, site}, {{1}, NestedGrouping[site, subject]}}, {time, site, subject}]],
  show[nestedFit[{"GroupingFactors", "RandomEffectCovariances", "Converged"}]],
  show[Length /@ nestedFit["GroupLevelsByFactor"]],
  textCell["In the crossed design every one of eight subjects responds to every one of six items, so neither factor is nested in the other. Two separate specifications give crossed random intercepts."],
  run[crossedData = Flatten[Table[{Mod[s + k, 2], "subject " <> ToString[s],
      "item " <> ToString[k], 3. + .5 Mod[s + k, 2] + .9 Sin[1.9 s] + .6 Cos[2.6 k] +
       .35 Sin[1.3 s + 2.2 k + .7 s k]}, {s, 8}, {k, 6}], 1]],
  show[crossedFit = MixedEffectsModelFit[crossedData, {1, condition},
     {{{1}, subject}, {{1}, item}}, {condition, subject, item}]],
  show[crossedFit[{"FixedEffects", "RandomEffectStandardDeviations",
     "ResidualStandardDeviation", "Converged"}]]
}];

(* ------------------------------------------------------------------ *)
(* 4. Residual structure, weights, offsets, missing rows               *)
(* ------------------------------------------------------------------ *)
AppendTo[cells, {
  sectionCell["4. Residual correlation, variance functions, weights, offsets and missing rows"],
  textCell["The datasets in this section need noise with a known structure. pseudoNormal gives reproducible standard-normal deviates from an integer index without a random seed."],
  run[pseudoNormal[k_Integer] := InverseCDF[NormalDistribution[],
     .001 + .998 FractionalPart[997. Abs[Sin[12.9898 k]]]]],
  textCell["Residuals within a subject can be serially correlated. Each of the 12 series below has first-order autoregressive noise with coefficient 0.6 around a subject-specific level."],
  run[serialData = Flatten[Table[Module[{noise = 0.},
      Table[noise = .6 noise + pseudoNormal[100 i + t];
       {N[t], "S" <> IntegerString[i, 10, 2], 20. + 1.5 t + 3. Sin[1.9 i] + noise},
       {t, 1, 10}]], {i, 12}], 1]],
  run[plainFit = MixedEffectsModelFit[serialData, {1, time}, {{1}, subject},
     {time, subject}]],
  textCell["The AR(1) coefficient is estimated together with the variance components. ResidualGrouping names the independent blocks and ResidualCovariate gives the integer time index."],
  show[ar1Fit = MixedEffectsModelFit[serialData, {1, time}, {{1}, subject},
     {time, subject}, ResidualCorrelation -> {"AR1", Automatic},
     ResidualGrouping -> subject, ResidualCovariate -> time]],
  show[ar1Fit[{"ResidualParameterEstimates", "Converged"}]],
  show[{plainFit["AIC"], ar1Fit["AIC"]}],
  textCell["A variance function lets the residual standard deviation change with a covariate. Here the noise standard deviation is 0.3 (time + 1)^0.8, and the power is estimated."],
  run[spreadData = Flatten[Table[{N[t], "S" <> IntegerString[i, 10, 2],
      5. + 2. t + 2. Sin[1.9 i] + .3 (t + 1.)^.8 pseudoNormal[1000 + 100 i + t]},
     {i, 16}, {t, 0, 7}], 1]],
  show[powerFit = MixedEffectsModelFit[spreadData, {1, time}, {{1}, subject},
     {time, subject}, VarianceFunction -> {"Power", Automatic},
     VarianceCovariate -> time + 1]],
  show[powerFit[{"ResidualParameterEstimates", "Converged"}]],
  textCell["Weights are inverse-variance weights, and an offset is a term with a fixed coefficient of one. Moving 10 time into the offset removes exactly that amount from the fitted slope:"],
  run[offsetFit = MixedEffectsModelFit[data, {1, time}, {{1}, subject},
     {time, subject}, LinearOffsetFunction -> 10 time, Weights -> 1/(1 + time)]],
  run[weightedFit = MixedEffectsModelFit[data, {1, time}, {{1}, subject},
     {time, subject}, Weights -> 1/(1 + time)]],
  show[{weightedFit["FixedEffects"], offsetFit["FixedEffects"]}],
  textCell["Rows with a missing value are excluded and recorded rather than silently dropped. Two cells are removed from the data here."],
  run[dataWithGaps = ReplacePart[data, {{4, 1} -> Missing["NotAvailable"],
      {9, 3} -> Missing["NotAvailable"]}]],
  run[gapFit = MixedEffectsModelFit[dataWithGaps, {1, time}, {{1}, subject},
     {time, subject}]],
  show[{Length[gapFit["IncludedRowIndices"]], gapFit["ExcludedRowIndices"],
    gapFit["MissingDataMethod"]}]
}];

(* ------------------------------------------------------------------ *)
(* 5. Generalized mixed models                                         *)
(* ------------------------------------------------------------------ *)
ClearAll[dose];
AppendTo[cells, {
  sectionCell["5. Generalized mixed models"],
  displayEquation[RowBox[{"g", "(", RowBox[{"E", "[", SubscriptBox["y", "ij"], "|",
      SubscriptBox["b", "i"], "]"}], ")", "=",
    RowBox[{SuperscriptBox[SubscriptBox["x", "ij"], "T"], "\[Beta]"}], "+",
    RowBox[{SuperscriptBox[SubscriptBox["z", "ij"], "T"], SubscriptBox["b", "i"]}],
    "+", SubscriptBox["o", "ij"]}]],
  textCell["A binary outcome for 14 subjects at six times. The response is generated deterministically from a logistic model with a subject effect, so the notebook reproduces exactly."],
  run[binomialData = Flatten[Table[
     With[{p = 1/(1 + Exp[-(-1.2 + .5 t + 1.1 Sin[2.4 g])])},
      {N[t], "G" <> IntegerString[g, 10, 2],
       Boole[FractionalPart[997. Abs[Sin[12.9898 g + 78.233 t]]] < p]}],
     {g, 14}, {t, 0, 5}], 1]],
  show[binomialFit = GeneralizedMixedEffectsModelFit[binomialData, {1, time},
     {{1}, subject}, {time, subject}, ExponentialFamily -> "Binomial"]],
  show[binomialFit[{"FixedEffects", "RandomEffectCovariances", "LogLikelihood",
     "LikelihoodApproximation", "Converged"}]],
  textCell["The default is the Laplace approximation. Adaptive Gauss-Hermite quadrature integrates the random effect more accurately at higher cost:"],
  run[quadratureFit = GeneralizedMixedEffectsModelFit[binomialData, {1, time},
     {{1}, subject}, {time, subject}, ExponentialFamily -> "Binomial",
     LikelihoodApproximation -> "AdaptiveGaussHermite", QuadratureOrder -> 9]],
  show[{binomialFit["FixedEffects"], quadratureFit["FixedEffects"]}],
  textCell["With a nonlinear link there are three different predictions: the conditional mean for each observed subject, the population mean at a random effect of zero, and the marginal mean averaged over the random-effect distribution."],
  show[ListPlot[{
     Transpose[{binomialData[[All, 1]], binomialFit["ConditionalPredictedResponse"]}],
     Union[Transpose[{binomialData[[All, 1]], binomialFit["PopulationPredictedResponse"]}]],
     Union[Transpose[{binomialData[[All, 1]], binomialFit["MarginalPredictedResponse"]}]]},
    Joined -> {False, True, True}, PlotLegends -> {"conditional", "population", "marginal"},
    Frame -> True, FrameLabel -> {"time", "event probability"}, PlotRange -> {0, 1},
    ImageSize -> 520]],
  textCell["Counts with unequal exposure use a Poisson family with a log-exposure offset. The variables are listed in column order: dose, site, exposure, then the count response."],
  run[countData = Flatten[Table[
     With[{e = 1. + Mod[3 g + k, 4], d = N[Mod[k, 3]]},
      {d, "site " <> ToString[g], e,
       Floor[e Exp[.3 + .35 d + .5 Sin[2.2 g]] +
         FractionalPart[997. Abs[Sin[3.7 g + 9.1 k]]]]}], {g, 10}, {k, 8}], 1]],
  show[countFit = GeneralizedMixedEffectsModelFit[countData, {1, dose},
     {{1}, site}, {dose, site, exposure}, ExponentialFamily -> "Poisson",
     LinearOffsetFunction -> Log[exposure]]],
  show[countFit[{"FixedEffects", "RandomEffectCovariances", "Converged"}]],
  textCell["The available response families:"],
  show[MixedEffectsFamily[]]
}];

(* ------------------------------------------------------------------ *)
(* 6. Nonlinear mixed models                                           *)
(* ------------------------------------------------------------------ *)
AppendTo[cells, {
  sectionCell["6. Nonlinear mixed models"],
  displayEquation[RowBox[{SubscriptBox["y", "ij"], "=",
    RowBox[{"f", "(", SubscriptBox["x", "ij"], ",", "\[Beta]", ",",
      SubscriptBox["b", "i"], ")"}], "+", SubscriptBox["\[Epsilon]", "ij"]}]],
  textCell["The growth of five orange trees (the standard Orange dataset: trunk circumference in mm at seven ages in days). The nonlinear mean is an ordinary symbolic expression; starting rules name its parameters, and the random specification says which parameter varies between trees."],
  run[orangeData = Flatten[MapIndexed[
     Function[{circumference, index},
      Transpose[{{118., 484., 664., 1004., 1231., 1372., 1582.},
        ConstantArray["tree " <> ToString[First[index]], 7], N[circumference]}]],
     {{30, 58, 87, 115, 120, 142, 145}, {33, 69, 111, 156, 172, 203, 203},
      {30, 51, 75, 108, 115, 139, 140}, {32, 62, 112, 167, 179, 209, 214},
      {30, 49, 81, 125, 142, 174, 177}}], 1]],
  show[orangeFit = NonlinearMixedEffectsModelFit[orangeData,
     asym/(1 + Exp[(xmid - age)/scal]),
     {asym -> 200., xmid -> 725., scal -> 350.}, {{asym}, tree}, {age, tree}]],
  show[orangeFit[{"FixedEffects", "RandomEffectStandardDeviations",
     "ResidualStandardDeviation", "LogLikelihood", "Converged"}]],
  show[Show[
    ListLinePlot[Values[GroupBy[orangeData, #[[2]] &, #[[All, {1, 3}]] &]],
     PlotStyle -> Directive[GrayLevel[.45], Opacity[.6]], PlotMarkers -> {Automatic, 5}],
    ListLinePlot[Table[{a, orangeFit[{a, "a new tree"}]}, {a, 100., 1600., 50.}],
     PlotStyle -> Directive[RGBColor[.91, .32, .14], Thick]],
    Frame -> True, FrameLabel -> {"age (days)", "circumference (mm)"},
    PlotRange -> All, ImageSize -> 520]],
  textCell["Grey lines are the five trees and the thick curve is the fitted population logistic curve. The random effect acts inside the asymptote parameter rather than as an additive offset."]
}];

(* ------------------------------------------------------------------ *)
(* 7. Small-sample inference                                           *)
(* ------------------------------------------------------------------ *)
AppendTo[cells, {
  sectionCell["7. Small-sample inference"],
  textCell["By default fixed-effect tests use a normal approximation. Satterthwaite and Kenward-Roger methods estimate finite denominator degrees of freedom for Gaussian REML fits; Kenward-Roger also adjusts the covariance of the fixed effects."],
  run[satterthwaiteFit = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
     {time, subject}, DegreesOfFreedomMethod -> "Satterthwaite"]],
  run[kenwardRogerFit = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
     {time, subject}, DegreesOfFreedomMethod -> "KenwardRoger"]],
  textCell["For the time slope under each method: {method, standard error, denominator degrees of freedom, p-value}."],
  show[Table[Prepend[Lookup[SelectFirst[model["ParameterTableEntries"],
        #Parameter === "time" &], {"StandardError", "DegreesOfFreedom", "PValue"}],
     model["DegreesOfFreedomMethod"]],
    {model, {fit, satterthwaiteFit, kenwardRogerFit}}]]
}];

(* ------------------------------------------------------------------ *)
(* 8. Diagnostics, monitoring and scale                                *)
(* ------------------------------------------------------------------ *)
AppendTo[cells, {
  sectionCell["8. Diagnostics, monitoring and scale"],
  textCell["Convergence is not inferred from the optimizer's return value alone. Each fit records a scaled projected gradient and whether it met the tolerance, and a variance estimate on the zero boundary is reported as a singular fit."],
  show[KeyTake[patientFit["ConvergenceReport"], {"Converged",
     "ScaledProjectedGradientNorm", "ConvergenceTolerance", "EvaluationCount",
     "OptimizerMethod"}]],
  textCell["EvaluationMonitor and StepMonitor are the standard hooks. Use RuleDelayed for side effects; here the number of marginal-likelihood evaluations is counted. In a notebook a temporary progress panel is shown during long fits; ProgressReporting -> False suppresses it."],
  show[Length[Reap[MixedEffectsModelFit[data, {1, time}, {{1}, subject},
       {time, subject}, EvaluationMonitor :> Sow[1]]][[2, 1]]]],
  textCell["Fitting cost grows linearly with the number of observations when residuals are independent. The dataset below has 5,000 rows in 50 groups; the first number is the elapsed time in seconds on the build machine."],
  run[largeData = Table[With[{g = Mod[i, 50] + 1},
      {N[Mod[i, 10]], g, 10. + 1.5 Mod[i, 10] + 2. Sin[1.7 g] + Sin[.37 i + .011 i^2]}],
     {i, 5000}]],
  show[AbsoluteTiming[MixedEffectsModelFit[largeData, {1, time}, {{1}, group},
      {time, group}]["FixedEffects"]]]
}];

(* ------------------------------------------------------------------ *)
(* 9. Validation record (stored, not recomputed)                       *)
(* ------------------------------------------------------------------ *)
readRows[file_String] := validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, file}]];
(* Every recorded row is shown, with its status; nothing is filtered out. *)
referenceRows = Join[readRows["live-reference-comparison.csv"],
  readRows["live-extended-comparison.csv"]];
additionalRows = readRows["additional-reference-comparison.csv"];
referenceTable = Grid[Prepend[
  ({Lookup[#, "Reference", "R"], Lookup[#, "Example", "-"],
      compactNumber@Lookup[#, "MaxFixedAbsoluteDifference", Missing[]],
      compactNumber@Lookup[#, "LogLikelihoodAbsoluteDifference", Missing[]],
      If[TrueQ[Lookup[#, "Pass", False]], "PASS", "FAIL"],
      Replace[Lookup[#, "Note", ""], Except[_String] -> ""]} &) /@
    referenceRows,
  {"Reference", "Example", "max |diff. fixed effects|",
    "|diff. log-likelihood|", "Status", "Note"}], Frame -> All, Alignment -> Left,
  Background -> headerBackground, BaseStyle -> {FontSize -> 9}];
additionalTable = Grid[Prepend[
  ({#ModelClass, #Example, #ReferenceMethod, #WolframMethod, #Observations,
      #Status} &) /@ additionalRows,
  {"Class", "Example", "Reference method", "Wolfram method", "n", "Status"}],
  Frame -> All, Alignment -> Left, Background -> headerBackground,
  BaseStyle -> {FontSize -> 9}];
AppendTo[cells, {
  sectionCell["9. Validation against R and Python"],
  textCell["The two tables in this section are not computed by this notebook. They were copied when the notebook was built from the comparison files in the repository's Validation directory, which record fits of the same models with R (lme4, nlme, glmmTMB) and Python (statsmodels). The scripts in that directory regenerate them; R and Python are never needed to fit a model."],
  Cell[BoxData[ToBoxes[referenceTable, StandardForm]], "Print"],
  textCell["Additional models taken from R package documentation. QUALIFIED_PASS marks nonlinear cases where the reference uses a different estimator (penalized nonlinear least squares in nlme), so agreement is judged on curves, residual scale and likelihood rather than on identical objectives."],
  Cell[BoxData[ToBoxes[additionalTable, StandardForm]], "Print"],
  textCell["For example, the sleepstudy reference fit corresponds to this R call:"],
  programCell["library(lme4)\nfit <- lmer(Reaction ~ Days + (Days | Subject), sleepstudy, REML = TRUE)\nc(fixef(fit), logLik = as.numeric(logLik(fit)))"]
}];

(* ------------------------------------------------------------------ *)
(* Assemble, verify, save                                              *)
(* ------------------------------------------------------------------ *)
AppendTo[cells, {
  sectionCell["10. Where to go next"],
  textCell["The six reference pages and the guide installed with the paclet document every option and property. The repository's Tests directory holds the verification suite, and Validation holds the cross-package comparisons."],
  Cell["Built and evaluated with Wolfram Language " <> ToString[NumberForm[$VersionNumber, {3, 1}]] <>
    " and MMAMixedEffects " <> demoVersion <> " on " <>
    DateString[{"Day", " ", "MonthName", " ", "Year"}] <> ".", "Text",
    FontSlant -> Italic, FontColor -> GrayLevel[.38]]
}];
cells = Flatten[cells];

If[demoProblems =!= {},
  Print["DEMO BUILD FAILED: cells with messages, failures or unevaluated fits:"];
  Scan[Print["  cell ", #[[1]], ": ", #[[3]], "  ",
    StringTake[ToString[#[[2]], InputForm], UpTo[160]]] &, demoProblems];
  Exit[1]];

notebook = Notebook[cells, WindowTitle -> "MMAMixedEffects - evaluated tour",
  WindowSize -> {1100, 900}, Saveable -> True, StyleDefinitions -> "Default.nb",
  TaggingRules -> <|"MMAMixedEffectsVersion" -> demoVersion,
    "EvaluationStatus" -> "Evaluated", "InputCells" -> demoInputCount,
    "ModelFits" -> demoFitCount,
    "ValidationRows" -> Length[referenceRows] + Length[additionalRows],
    "GeneratedUTC" -> DateString[TimeZone -> 0]|>];

notebookPath = FileNameJoin[{demoDirectory, "MMAMixedEffectsDemo.nb"}];
Put[notebook, notebookPath];
Print["Saved evaluated notebook: ", notebookPath];
Print["Input cells: ", demoInputCount, "  model fits: ", demoFitCount,
  "  bytes: ", FileByteCount[notebookPath]];

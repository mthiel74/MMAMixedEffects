validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataDirectory = FileNameJoin[{validationDirectory, "AdditionalData"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[worker, machine, block, variety, nitro, dog, side, day, mare,
  occasion, sine, cosine, wafer, site, voltage, pig, time, period, herd,
  size, obs, female, id, f1, f2b, minedno, group, food, sex, interaction, nest,
  brood, plant, conc, subject, dose, run, chick, asym, xmid, scal, lrc,
  c0, a1, lrc1, a2, lrc2, vm, k, lke, lka, lcl];

readData[name_String] := Rest@validationReadCSV[
  FileNameJoin[{dataDirectory, name <> ".csv"}]];

SetAttributes[fitChecked, HoldRest];
fitChecked[label_String, expression_] := Module[{elapsed, fit},
  {elapsed, fit} = AbsoluteTiming[expression];
  Print[label, ": ", NumberForm[elapsed, {9, 3}], " s; ",
    If[Head[fit] === MixedEffectsModel,
      "converged=" <> ToString[fit["Converged"]] <>
        "; singular=" <> ToString[fit["SingularFit"]], "FAILED"]];
  fit
];

rows = {};
add[example_, class_, method_, quantity_, name_, value_, observations_] :=
  AppendTo[rows, {example, class, method, observations, quantity, name,
    If[NumericQ[value], N[value], value]}];

output = FileNameJoin[{validationDirectory, "wolfram-additional-reference-results.csv"}];
checkpoint[] := validationWriteCSV[output, Prepend[rows,
  {"Example", "ModelClass", "Method", "Observations", "Quantity", "Name", "Value"}]];

emitModel[example_, class_, method_, fit_MixedEffectsModel] := Module[
  {n = Length[fit["Response"]], fixed, covariances, matrix, parameters,
   fittedValues},
  fixed = N@Values[fit["FixedEffects"]];
  Do[add[example, class, method, "FixedEffect", "beta" <> ToString[i],
    fixed[[i]], n], {i, Length[fixed]}];
  covariances = Values[fit["RandomEffectCovariances"]];
  Do[matrix = N[covariances[[g]]];
    Do[add[example, class, method, "RandomCovariance",
      "Random" <> ToString[g] <> "[" <> ToString[i] <> "," <>
        ToString[j] <> "]", matrix[[i, j]], n],
      {i, Length[matrix]}, {j, Length[matrix]}], {g, Length[covariances]}];
  If[NumericQ[fit["ResidualVariance"]],
    add[example, class, method, "ResidualVariance", "Residual",
      fit["ResidualVariance"], n]];
  If[NumericQ[fit["Dispersion"]],
    add[example, class, method, "Dispersion", "Dispersion", fit["Dispersion"], n]];
  parameters = If[MemberQ[fit["Properties"], "FamilyParameters"],
    fit["FamilyParameters"], <||>];
  If[AssociationQ[parameters], KeyValueMap[
    If[NumericQ[#2], add[example, class, method, "FamilyParameter", ToString[#1], #2, n]] &,
    parameters]];
  fittedValues = Take[N@fit["ConditionalPredictedResponse"], UpTo[5]];
  Do[add[example, class, method, "FittedResponse", "row" <> ToString[i],
    fittedValues[[i]], n], {i, Length[fittedValues]}];
  add[example, class, method, "LogLikelihood", "logLik", fit["LogLikelihood"], n];
  add[example, class, method, "AIC", "AIC", fit["AIC"], n];
  add[example, class, method, "BIC", "BIC", fit["BIC"], n];
  add[example, class, method, "Converged", "Converged", fit["Converged"], n];
  add[example, class, method, "SingularFit", "SingularFit", fit["SingularFit"], n]
];
emitModel[example_, class_, method_, other_] :=
  add[example, class, method, "Failure", "Fit", ToString[InputForm[other]], 0];

(* Six additional Gaussian linear mixed models. *)

machines = ({#[[1]], Switch[#[[2]], "A", 1, "B", 2, "C", 3], #[[3]]} &) /@
  readData["machines"];
machinesFit = fitChecked["Machines worker blocks",
  MixedEffectsModelFit[machines,
    {1, Boole[machine == 2], Boole[machine == 3]}, {{1}, worker},
    {worker, machine}, Method -> "REML", OptimizationStarts -> 3,
    MaxIterations -> 320]];
emitModel["machines-worker-block", "GaussianLinear", "REML", machinesFit];
checkpoint[];

oats = readData["oats"];
oatsFit = fitChecked["Oats split plot",
  MixedEffectsModelFit[oats, {1, nitro},
    {{{1}, block}, {{1}, NestedGrouping[block, variety]}},
    {block, variety, nitro}, Method -> "REML", OptimizationStarts -> 3,
    MaxIterations -> 360]];
emitModel["oats-split-plot", "GaussianLinear", "REML", oatsFit];
checkpoint[];

pixel = readData["pixel"];
pixelFit = fitChecked["Pixel nested slopes",
  MixedEffectsModelFit[pixel, {1, day, day^2},
    {{{1, day}, dog}, {{1}, NestedGrouping[dog, side]}}, {dog, side, day},
    Method -> "REML", OptimizationStarts -> 3, MaxIterations -> 420]];
emitModel["pixel-nested-slopes", "GaussianLinear", "REML", pixelFit];
checkpoint[];

ovary = readData["ovary"];
ovaryFit = fitChecked["Ovary AR1",
  MixedEffectsModelFit[ovary, {1, sine, cosine},
    {{{1}, mare}, {{sine}, mare}}, {mare, time, occasion, sine, cosine},
    Method -> "REML", ResidualGrouping -> mare,
    ResidualCovariate -> occasion,
    ResidualCorrelation -> <|"Type" -> "AR1", "Phi" -> Automatic|>,
    OptimizationStarts -> 3, MaxIterations -> 500]];
emitModel["ovary-ar1", "GaussianLinear", "REML", ovaryFit];
checkpoint[];
If[Head[ovaryFit] === MixedEffectsModel,
  add["ovary-ar1", "GaussianLinear", "REML", "ResidualCorrelation", "AR1.Phi",
    Lookup[ovaryFit["ResidualParameterEstimates"], "ResidualCorrelation.Phi",
      Missing["NotAvailable"]], Length[ovaryFit["Response"]]]];

waferData = readData["wafer"];
waferFit = fitChecked["Wafer deep nesting",
  MixedEffectsModelFit[waferData, {1, voltage, voltage^2},
    {{{1}, wafer}, {{voltage}, wafer}, {{voltage^2}, wafer},
     {{1}, NestedGrouping[wafer, site]},
     {{voltage}, NestedGrouping[wafer, site]},
     {{voltage^2}, NestedGrouping[wafer, site]}},
    {wafer, site, voltage}, Method -> "REML", OptimizationStarts -> 3,
    MaxIterations -> 600]];
emitModel["wafer-deep-nesting", "GaussianLinear", "REML", waferFit];
checkpoint[];

dietoxData = readData["dietox"];
dietoxFit = fitChecked["Dietox pig growth",
  MixedEffectsModelFit[dietoxData, {1, time}, {{1, time}, pig}, {pig, time},
    Method -> "REML", OptimizationStarts -> 1, MaxIterations -> 320]];
emitModel["dietox-pig-growth", "GaussianLinear", "REML", dietoxFit];
checkpoint[];

(* Six additional generalized mixed models. *)

cbpp = readData["cbpp-extra"];
cbppCounts = ({#[[1]], #[[2]], #[[3]], #[[4]], #[[5]]} &) /@ cbpp;
cbppWeightFit = fitChecked["cbpp grouped trials",
  GeneralizedMixedEffectsModelFit[cbppCounts,
    {1, Boole[period == 2], Boole[period == 3], Boole[period == 4]},
    {{1}, herd}, {period, herd, obs, size}, ExponentialFamily -> "Binomial",
    Trials -> size, LikelihoodApproximation -> "Laplace",
    OptimizationStarts -> 2, MaxIterations -> 340, InnerMaxIterations -> 140]];
emitModel["cbpp-proportion-weights", "Generalized", "Laplace", cbppWeightFit];
checkpoint[];

cbppOLREFit = fitChecked["cbpp observation-level overdispersion",
  GeneralizedMixedEffectsModelFit[cbppCounts,
    {1, Boole[period == 2], Boole[period == 3], Boole[period == 4]},
    {{{1}, herd}, {{1}, obs}}, {period, herd, obs, size},
    ExponentialFamily -> "Binomial", Trials -> size,
    LikelihoodApproximation -> "Laplace", OptimizationStarts -> 2,
    MaxIterations -> 400, InnerMaxIterations -> 160]];
emitModel["cbpp-observation-overdispersion", "Generalized", "Laplace", cbppOLREFit];
checkpoint[];

binaryData = readData["glmmadaptive-binary"];
binaryFit = fitChecked["GLMMadaptive longitudinal binary",
  GeneralizedMixedEffectsModelFit[binaryData,
    {1, female, time, female time}, {{1}, id}, {id, time, female},
    ExponentialFamily -> "Binomial",
    LikelihoodApproximation -> "AdaptiveGaussHermite", QuadratureOrder -> 5,
    MaxQuadraturePoints -> 200000, OptimizationStarts -> 1,
    OptimizationMethod -> "QuasiNewton", MaxIterations -> 220,
    InnerMaxIterations -> 130]];
emitModel["glmmadaptive-binary", "Generalized", "AGHQ5", binaryFit];
checkpoint[];

poissonData = readData["glmmadaptive-poisson"];
poissonFit = fitChecked["GLMMadaptive longitudinal Poisson",
  GeneralizedMixedEffectsModelFit[poissonData,
    {1, female, time, female time}, {{1}, id}, {id, time, female},
    ExponentialFamily -> "Poisson",
    LikelihoodApproximation -> "AdaptiveGaussHermite", QuadratureOrder -> 5,
    MaxQuadraturePoints -> 200000, OptimizationStarts -> 1,
    OptimizationMethod -> "QuasiNewton", MaxIterations -> 220,
    InnerMaxIterations -> 130]];
emitModel["glmmadaptive-poisson", "Generalized", "AGHQ5", poissonFit];
checkpoint[];

salamanders = readData["salamanders"];
salamandersFit = fitChecked["Salamanders negative-binomial habitat model",
  GeneralizedMixedEffectsModelFit[salamanders, {1, minedno}, {{1}, site},
    {minedno, site}, ExponentialFamily -> "NegativeBinomial2",
    DispersionParameter -> Automatic, LikelihoodApproximation -> "Laplace",
    OptimizationStarts -> 1, OptimizationMethod -> "Automatic",
    MaxIterations -> 260, InnerMaxIterations -> 150]];
emitModel["salamanders-nb2", "Generalized", "Laplace", salamandersFit];
checkpoint[];

salamandersPoissonFit = fitChecked["Salamanders Poisson habitat model",
  GeneralizedMixedEffectsModelFit[salamanders, {1, minedno}, {{1}, site},
    {minedno, site}, ExponentialFamily -> "Poisson",
    LikelihoodApproximation -> "Laplace", OptimizationStarts -> 1,
    OptimizationMethod -> "Automatic", MaxIterations -> 220,
    InnerMaxIterations -> 130]];
emitModel["salamanders-poisson", "Generalized", "Laplace",
  salamandersPoissonFit];
checkpoint[];

(* Six genuinely additional nonlinear mixed models. *)

co2 = readData["co2"];
co2Fit = fitChecked["CO2 asymptotic uptake",
  NonlinearMixedEffectsModelFit[co2,
    asym (1. - Exp[-Exp[lrc] (conc - c0)]),
    {asym -> 30., lrc -> -4.5, c0 -> 52.}, {{asym}, plant}, {plant, conc},
    Method -> "Laplace", OptimizationStarts -> 3, MaxIterations -> 380,
    InnerMaxIterations -> 150]];
emitModel["co2-asymptotic-uptake", "Nonlinear", "Laplace", co2Fit];
checkpoint[];

indometh = readData["indometh"];
indomethFit = fitChecked["Indometh biexponential pharmacokinetics",
  NonlinearMixedEffectsModelFit[indometh,
    a1 Exp[-Exp[lrc1] time] + a2 Exp[-Exp[lrc2] time],
    {a1 -> 3., lrc1 -> 1., a2 -> .6, lrc2 -> -1.3}, {{a1, a2}, subject},
    {subject, time}, Method -> "Laplace", OptimizationStarts -> 4,
    MaxIterations -> 500, InnerMaxIterations -> 180]];
emitModel["indometh-biexponential", "Nonlinear", "Laplace", indomethFit];
checkpoint[];

muscle = readData["muscle"];
muscleFit = fitChecked["Muscle Michaelis-Menten",
  NonlinearMixedEffectsModelFit[muscle, vm conc/(k + conc),
    {vm -> 37., k -> 1.75}, {{vm}, group}, {group, conc},
    Method -> "Laplace", OptimizationStarts -> 3, MaxIterations -> 360,
    InnerMaxIterations -> 150]];
emitModel["muscle-michaelis-menten", "Nonlinear", "Laplace", muscleFit];
checkpoint[];

theoph = readData["theoph"];
theophFit = fitChecked["Theophylline oral pharmacokinetics",
  NonlinearMixedEffectsModelFit[theoph,
    dose Exp[lke + lka - lcl]/(Exp[lka] - Exp[lke])
      (Exp[-Exp[lke] time] - Exp[-Exp[lka] time]),
    {lke -> -2.5, lka -> .5, lcl -> -3.}, {{lka, lcl}, subject},
    {subject, dose, time}, Method -> "Laplace", OptimizationStarts -> 4,
    MaxIterations -> 550, InnerMaxIterations -> 200]];
emitModel["theoph-oral-pk", "Nonlinear", "Laplace", theophFit];
checkpoint[];

dnase = readData["dnase"];
dnaseFit = fitChecked["DNase logistic boundary fit",
  NonlinearMixedEffectsModelFit[dnase,
    asym/(1. + Exp[(xmid - conc)/scal]),
    {asym -> 2.3, xmid -> 1.5, scal -> .5}, {{asym}, run}, {run, conc},
    Method -> "Laplace", OptimizationStarts -> 3, MaxIterations -> 420,
    InnerMaxIterations -> 160]];
emitModel["dnase-logistic-boundary", "Nonlinear", "Laplace", dnaseFit];
checkpoint[];

chick = readData["chickweight"];
chickFit = fitChecked["ChickWeight logistic growth",
  NonlinearMixedEffectsModelFit[chick,
    asym/(1. + Exp[(xmid - time)/scal]),
    {asym -> 250., xmid -> 12., scal -> 4.}, {{asym}, group}, {group, time},
    Method -> "Laplace", OptimizationStarts -> 3, MaxIterations -> 500,
    InnerMaxIterations -> 180]];
emitModel["chickweight-logistic-growth", "Nonlinear", "Laplace", chickFit];
checkpoint[];

validationWriteCSV[output, Prepend[rows,
  {"Example", "ModelClass", "Method", "Observations", "Quantity", "Name", "Value"}]];
Print["Saved ", output];
Print["Models: ", Length[DeleteDuplicates[rows[[All, 1]]]],
  "; rows: ", Length[rows]];
Print["Source SHA256 ", validationFileSHA256[
  FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]]];
Exit[0];

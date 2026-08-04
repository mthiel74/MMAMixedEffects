validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataDirectory = FileNameJoin[{validationDirectory, "AdditionalData"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[group, f1, f2b, minedno, site, food, sex, interaction, nest, brood, plant, conc,
  subject, dose, run, time, asym, xmid, scal, lrc, c0, a1, lrc1, a2,
  lrc2, vm, k, lke, lka, lcl];
readData[name_String] := Rest@validationReadCSV[
  FileNameJoin[{dataDirectory, name <> ".csv"}]];

output = FileNameJoin[{validationDirectory,
  "wolfram-additional-reference-results.csv"}];
rows = If[FileExistsQ[output], Rest@validationReadCSV[output], {}];
rows = Select[rows, !MemberQ[{"glmmadaptive-zip", "owls-zinb1-offset"}, First[#]] &];
checkpoint[] := validationWriteCSV[output, Prepend[rows,
  {"Example", "ModelClass", "Method", "Observations", "Quantity", "Name", "Value"}]];
beginExample[example_String] :=
  rows = Select[rows, First[#] =!= example &];
add[example_, class_, method_, quantity_, name_, value_, observations_] :=
  AppendTo[rows, {example, class, method, observations, quantity, name,
    If[NumericQ[value], N[value], value]}];

SetAttributes[fitChecked, HoldRest];
fitChecked[label_String, expression_] := Module[{elapsed, fit},
  {elapsed, fit} = AbsoluteTiming[expression];
  Print[label, ": ", NumberForm[elapsed, {9, 3}], " s; ",
    If[Head[fit] === MixedEffectsModel,
      "converged=" <> ToString[fit["Converged"]] <>
        "; singular=" <> ToString[fit["SingularFit"]], "FAILED"]];
  fit
];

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
  If[NumericQ[fit["ResidualVariance"]], add[example, class, method,
    "ResidualVariance", "Residual", fit["ResidualVariance"], n]];
  If[NumericQ[fit["Dispersion"]], add[example, class, method,
    "Dispersion", "Dispersion", fit["Dispersion"], n]];
  parameters = If[MemberQ[fit["Properties"], "FamilyParameters"],
    fit["FamilyParameters"], <||>];
  If[AssociationQ[parameters], KeyValueMap[
    If[NumericQ[#2], add[example, class, method, "FamilyParameter",
      ToString[#1], #2, n]] &, parameters]];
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

beginExample["salamanders-nb2"];
salamanders = readData["salamanders"];
salamandersFit = fitChecked["Salamanders negative-binomial habitat model",
  GeneralizedMixedEffectsModelFit[salamanders, {1, minedno}, {{1}, site},
    {minedno, site}, ExponentialFamily -> "NegativeBinomial2",
    DispersionParameter -> Automatic, LikelihoodApproximation -> "Laplace",
    OptimizationStarts -> 1, OptimizationMethod -> "Automatic",
    MaxIterations -> 260, InnerMaxIterations -> 150]];
emitModel["salamanders-nb2", "Generalized", "Laplace", salamandersFit];
checkpoint[];

beginExample["salamanders-poisson"];
salamandersPoissonFit = fitChecked["Salamanders Poisson habitat model",
  GeneralizedMixedEffectsModelFit[salamanders, {1, minedno}, {{1}, site},
    {minedno, site}, ExponentialFamily -> "Poisson",
    LikelihoodApproximation -> "Laplace", OptimizationStarts -> 1,
    OptimizationMethod -> "Automatic", MaxIterations -> 220,
    InnerMaxIterations -> 130]];
emitModel["salamanders-poisson", "Generalized", "Laplace",
  salamandersPoissonFit];
checkpoint[];

beginExample["co2-asymptotic-uptake"];
co2 = readData["co2"];
co2Fit = fitChecked["CO2 asymptotic uptake",
  NonlinearMixedEffectsModelFit[co2,
    asym (1. - Exp[-Exp[lrc] (conc - c0)]),
    {asym -> 30., lrc -> -4.5, c0 -> 52.}, {{asym}, plant}, {plant, conc},
    Method -> "Laplace", OptimizationStarts -> 3, MaxIterations -> 380,
    InnerMaxIterations -> 150]];
emitModel["co2-asymptotic-uptake", "Nonlinear", "Laplace", co2Fit];
checkpoint[];

beginExample["indometh-biexponential"];
indometh = readData["indometh"];
indomethFit = fitChecked["Indometh biexponential pharmacokinetics",
  NonlinearMixedEffectsModelFit[indometh,
    a1 Exp[-Exp[lrc1] time] + a2 Exp[-Exp[lrc2] time],
    {a1 -> 3., lrc1 -> 1., a2 -> .6, lrc2 -> -1.3}, {{a1, a2}, subject},
    {subject, time}, Method -> "Laplace", OptimizationStarts -> 4,
    MaxIterations -> 500, InnerMaxIterations -> 180]];
emitModel["indometh-biexponential", "Nonlinear", "Laplace", indomethFit];
checkpoint[];

beginExample["muscle-michaelis-menten"];
muscle = readData["muscle"];
muscleFit = fitChecked["Muscle Michaelis-Menten",
  NonlinearMixedEffectsModelFit[muscle, vm conc/(k + conc),
    {vm -> 37., k -> 1.75}, {{vm}, group}, {group, conc},
    Method -> "Laplace", OptimizationStarts -> 3, MaxIterations -> 360,
    InnerMaxIterations -> 150]];
emitModel["muscle-michaelis-menten", "Nonlinear", "Laplace", muscleFit];
checkpoint[];

beginExample["theoph-oral-pk"];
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

beginExample["dnase-logistic-boundary"];
dnase = readData["dnase"];
dnaseFit = fitChecked["DNase logistic boundary fit",
  NonlinearMixedEffectsModelFit[dnase,
    asym/(1. + Exp[(xmid - conc)/scal]),
    {asym -> 2.3, xmid -> 1.5, scal -> .5}, {{asym}, run}, {run, conc},
    Method -> "Laplace", OptimizationStarts -> 3, MaxIterations -> 420,
    InnerMaxIterations -> 160]];
emitModel["dnase-logistic-boundary", "Nonlinear", "Laplace", dnaseFit];
checkpoint[];

beginExample["chickweight-logistic-growth"];
chick = readData["chickweight"];
chickFit = fitChecked["ChickWeight logistic growth",
  NonlinearMixedEffectsModelFit[chick,
    asym/(1. + Exp[(xmid - time)/scal]),
    {asym -> 250., xmid -> 12., scal -> 4.}, {{asym}, group}, {group, time},
    Method -> "Laplace", OptimizationStarts -> 3, MaxIterations -> 500,
    InnerMaxIterations -> 180]];
emitModel["chickweight-logistic-growth", "Nonlinear", "Laplace", chickFit];
checkpoint[];

Print["Tail complete. Models now present: ",
  Length[DeleteDuplicates[rows[[All, 1]]]], "; rows: ", Length[rows]];
Exit[0];

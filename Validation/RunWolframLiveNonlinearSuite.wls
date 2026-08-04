validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataDirectory = FileNameJoin[{validationDirectory, "Data"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[age, tree, seed, time, plot, asym, xmid, scal, r0, lrc];
readData[name_String] := Rest@validationReadCSV[FileNameJoin[{dataDirectory, name}]];

SetAttributes[fitChecked, HoldRest];
fitChecked[label_String, expression_] := Module[{elapsed, fit},
  {elapsed, fit} = AbsoluteTiming[expression];
  Print[label, ": ", N[elapsed], " s; converged=",
    If[Head[fit] === MixedEffectsModel, fit["Converged"], False]];
  If[Head[fit] =!= MixedEffectsModel, Print[label, " FAILED"]; Exit[2]];
  fit
];

pad[values_List, length_Integer] := PadRight[Take[values, UpTo[length]], length,
  Missing["NotAvailable"]];

resultRow[example_, fit_] := Module[
  {fixed = pad[N@Values[fit["FixedEffects"]], 3], covariances,
   randomVariance},
  covariances = Values[fit["RandomEffectCovariances"]];
  randomVariance = First[covariances][[1, 1]];
  {example, "GaussianNonlinear", "ML", Length[fit["Response"]],
    fixed[[1]], fixed[[2]], fixed[[3]], randomVariance,
    fit["ResidualVariance"], fit["LogLikelihood"], fit["AIC"],
    fit["Converged"], fit["SingularFit"]}
];

orange = readData["orange.csv"];
orangeFit = fitChecked["Orange logistic growth",
  NonlinearMixedEffectsModelFit[orange,
    asym/(1. + Exp[(xmid - age)/scal]),
    {asym -> 200., xmid -> 725., scal -> 350.}, {{asym}, tree},
    {age, tree}, Method -> "Laplace", OptimizationStarts -> 3,
    MaxIterations -> 300, InnerMaxIterations -> 120]];

loblolly = readData["loblolly.csv"];
loblollyFit = fitChecked["Loblolly asymptotic growth",
  NonlinearMixedEffectsModelFit[loblolly,
    asym + (r0 - asym) Exp[-Exp[lrc] age],
    {asym -> 100., r0 -> -8., lrc -> -3.}, {{asym}, seed},
    {age, seed}, Method -> "Laplace", OptimizationStarts -> 3,
    MaxIterations -> 300, InnerMaxIterations -> 120]];

soybean = readData["soybean-1988-F.csv"];
soybeanFit = fitChecked["Soybean logistic growth",
  NonlinearMixedEffectsModelFit[soybean,
    asym/(1. + Exp[(xmid - time)/scal]),
    {asym -> 20., xmid -> 55., scal -> 10.}, {{asym}, plot},
    {time, plot}, Method -> "Laplace", OptimizationStarts -> 3,
    MaxIterations -> 300, InnerMaxIterations -> 120]];

header = {"Example", "ModelClass", "Method", "Observations", "Fixed1",
  "Fixed2", "Fixed3", "Random1Variance", "ResidualVariance",
  "LogLikelihood", "AIC", "Converged", "SingularFit"};
rows = {
  resultRow["orange-logistic", orangeFit],
  resultRow["loblolly-asymptotic", loblollyFit],
  resultRow["soybean-logistic", soybeanFit]
};

output = FileNameJoin[{validationDirectory, "wolfram-live-nonlinear-results.csv"}];
validationWriteCSV[output, Prepend[rows, header]];
Print["Saved ", output];
Exit[0];

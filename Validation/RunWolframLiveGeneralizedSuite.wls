validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataDirectory = FileNameJoin[{validationDirectory, "Data"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[period, herd, size, x, group, exposure, age, subject, time, diet, rat];
readData[name_String] := Rest@validationReadCSV[FileNameJoin[{dataDirectory, name}]];

SetAttributes[fitChecked, HoldRest];
fitChecked[label_String, expression_] := Module[{elapsed, fit},
  {elapsed, fit} = AbsoluteTiming[expression];
  Print[label, ": ", N[elapsed], " s; converged=",
    If[Head[fit] === MixedEffectsModel, fit["Converged"], False]];
  If[Head[fit] =!= MixedEffectsModel, Print[label, " FAILED"]; Exit[2]];
  fit
];

cbppRaw = readData["cbpp.csv"];
cbpp = ({#[[1]], #[[2]], #[[4]], #[[3]]} &) /@ cbppRaw;
cbppBasis = {1, Boole[period == 2], Boole[period == 3],
  Boole[period == 4]};

cbppLaplace = fitChecked["cbpp binomial Laplace",
  GeneralizedMixedEffectsModelFit[cbpp, cbppBasis, {{1}, herd},
    {period, herd, size}, ExponentialFamily -> "Binomial", Trials -> size,
    LikelihoodApproximation -> "Laplace", OptimizationStarts -> 2,
    MaxIterations -> 300, InnerMaxIterations -> 120]];

cbppAGHQ = fitChecked["cbpp binomial AGHQ9",
  GeneralizedMixedEffectsModelFit[cbpp, cbppBasis, {{1}, herd},
    {period, herd, size}, ExponentialFamily -> "Binomial", Trials -> size,
    LikelihoodApproximation -> "AdaptiveGaussHermite", QuadratureOrder -> 9,
    OptimizationStarts -> 2, MaxIterations -> 300, InnerMaxIterations -> 120]];

poissonRaw = readData["poisson-offset.csv"];
poisson = ({#[[3]], #[[1]], #[[4]], #[[5]]} &) /@ poissonRaw;
poissonAGHQ = fitChecked["Poisson exposure AGHQ9",
  GeneralizedMixedEffectsModelFit[poisson, {1, x}, {{1}, group},
    {x, group, exposure}, ExponentialFamily -> "Poisson",
    LinearOffsetFunction -> Log[exposure],
    LikelihoodApproximation -> "AdaptiveGaussHermite", QuadratureOrder -> 9,
    OptimizationStarts -> 2, MaxIterations -> 300, InnerMaxIterations -> 120]];

gammaRaw = readData["gamma-glmm.csv"];
gamma = ({#[[3]], #[[1]], #[[4]]} &) /@ gammaRaw;
gammaLaplace = fitChecked["Gamma log-link Laplace",
  GeneralizedMixedEffectsModelFit[gamma, {1, x}, {{1}, group}, {x, group},
    ExponentialFamily -> "Gamma", LinkFunction -> "Log",
    DispersionParameter -> Automatic, LikelihoodApproximation -> "Laplace",
    OptimizationStarts -> 2, MaxIterations -> 300, InnerMaxIterations -> 120]];

orthodont = readData["orthodont.csv"];
orthodontCS = fitChecked["Orthodont compound-symmetry residuals",
  MixedEffectsModelFit[orthodont, {1, age}, {{1, age}, subject}, {age, subject},
    Method -> "REML", ResidualGrouping -> subject,
    ResidualCorrelation -> <|"Type" -> "CompoundSymmetry", "Rho" -> Automatic|>,
    OptimizationStarts -> 2, MaxIterations -> 350]];

bodyweightRaw = readData["bodyweight.csv"];
bodyweight = ({#[[2]], #[[4]], #[[3]], #[[1]]} &) /@ bodyweightRaw;
bodyweightBasis = {1, time, Boole[diet == 2], Boole[diet == 3],
  time Boole[diet == 2], time Boole[diet == 3]};
bodyweightPower = fitChecked["BodyWeight power variance by Time",
  MixedEffectsModelFit[bodyweight, bodyweightBasis, {{1, time}, rat},
    {time, diet, rat}, Method -> "REML", VarianceCovariate -> time,
    VarianceFunction -> <|"Type" -> "Power", "Power" -> Automatic|>,
    OptimizationStarts -> 3, MaxIterations -> 450]];

randomVariance[fit_] := First[Values[fit["RandomEffectCovariances"]]][[1, 1]];
emitFit[example_, fit_, method_] := Module[{fixed = Values[fit["FixedEffects"]]},
  Join[Table[{example, "FixedEffect", ToString[i], N[fixed[[i]]], method},
      {i, Length[fixed]}],
    {{example, "RandomVariance", "group", N[randomVariance[fit]], method},
     {example, "Dispersion", "dispersion", N[fit["Dispersion"]], method},
     {example, "LogLikelihood", "logLik", N[fit["LogLikelihood"]], method},
     {example, "Converged", "Converged", fit["Converged"], method}}]
];

rows = Join[
  emitFit["cbpp-binomial-laplace", cbppLaplace, "Laplace"],
  emitFit["cbpp-binomial-aghq9", cbppAGHQ, "AGHQ9"],
  emitFit["poisson-exposure-aghq9", poissonAGHQ, "AGHQ9"],
  emitFit["gamma-log-glmm", gammaLaplace, "Laplace"],
  emitFit["orthodont-compound-symmetry", orthodontCS, "REML"],
  emitFit["bodyweight-varpower-time", bodyweightPower, "REML"],
  {{"orthodont-compound-symmetry", "ResidualCorrelation", "rho",
    Lookup[orthodontCS["ResidualParameterEstimates"], "ResidualCorrelation.Rho",
      Missing["NotAvailable"]], "REML"},
   {"bodyweight-varpower-time", "VarianceFunction", "power",
    Lookup[bodyweightPower["ResidualParameterEstimates"],
      "VarianceFunction.Power", Missing["NotAvailable"]], "REML"}}
];

output = FileNameJoin[{validationDirectory, "wolfram-live-extended-results.csv"}];
validationWriteCSV[output, Prepend[rows,
  {"Example", "Quantity", "Name", "Value", "Method"}]];
Print["Saved ", output];
Exit[0];

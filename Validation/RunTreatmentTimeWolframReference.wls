validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataFile = FileNameJoin[{validationDirectory, "Data", "treatment-time-iid.csv"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[time, treatment, patient];
data = Rest@validationReadCSV[dataFile];
naive = LinearModelFit[data[[All, {1, 2, 4}]],
  {1, time, treatment, time treatment}, {time, treatment}];

{elapsed, mixed} = AbsoluteTiming[MixedEffectsModelFit[
  data, {1, time, treatment, time treatment}, {{1}, patient},
  {time, treatment, patient}, Method -> "REML",
  OptimizationStarts -> 1, OptimizationMethod -> "QuasiNewton",
  MaxIterations -> 240, ProgressReporting -> False]];

If[Head[mixed] =!= MixedEffectsModel,
  Print["Treatment-by-time fit did not return a MixedEffectsModel."];
  Exit[2]
];

contrast = {0., 0., 1., 5.};
parameterValues[value_] := If[AssociationQ[value], Values[value], value];
naiveBeta = N[parameterValues@naive["BestFitParameters"]];
naiveCovariance = N[naive["CovarianceMatrix"]];
mixedBeta = N[parameterValues@mixed["FixedEffects"]];
mixedCovariance = N[mixed["FixedEffectCovariance"]];
randomVariance = First@Flatten[Values[mixed["RandomEffectCovariances"]]];

contrastSummary[beta_, covariance_] := Module[{estimate, standardError},
  estimate = contrast.beta;
  standardError = Sqrt[contrast.covariance.contrast];
  {estimate, standardError,
    2. (1. - CDF[NormalDistribution[], Abs[estimate/standardError]])}
];

naiveFinal = contrastSummary[naiveBeta, naiveCovariance];
mixedFinal = contrastSummary[mixedBeta, mixedCovariance];

header = {"Implementation", "Method", "FixedIntercept", "FixedTime",
  "FixedTreatment", "FixedTreatmentTime", "RandomInterceptVariance",
  "ResidualVariance", "LogLikelihood", "FinalVisitContrast",
  "FinalVisitSE", "FinalVisitPValue", "Converged", "ElapsedSeconds"};
row = {"Wolfram", "REML", Sequence @@ mixedBeta, randomVariance,
  mixed["ResidualVariance"], mixed["LogLikelihood"], Sequence @@ mixedFinal,
  mixed["Converged"], elapsed};

validationWriteCSV[
  FileNameJoin[{validationDirectory, "treatment-time-wolfram.csv"}],
  {header, row}
];
validationWriteCSV[
  FileNameJoin[{validationDirectory, "treatment-time-naive.csv"}],
  {{"Implementation", "FixedIntercept", "FixedTime", "FixedTreatment",
      "FixedTreatmentTime", "FinalVisitContrast", "FinalVisitSE",
      "FinalVisitPValue"},
    {"Wolfram-LinearModelFit", Sequence @@ naiveBeta, Sequence @@ naiveFinal}}
];

Print[InputForm[AssociationThread[header, row]]];
Print["Naive final-visit contrast: ", InputForm[naiveFinal]];
If[TrueQ[mixed["Converged"]], Exit[0], Exit[1]];

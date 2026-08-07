validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataFile = FileNameJoin[{validationDirectory, "Data", "treatment-time-iid.csv"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[time, treatment, patient, v1, v2, v3, v4, v5];
data = Rest@validationReadCSV[dataFile];
fitOptions = {Method -> "REML", OptimizationStarts -> 1,
  OptimizationMethod -> "QuasiNewton", MaxIterations -> 300,
  ProgressReporting -> False};

base = MixedEffectsModelFit[data,
  {1, time, treatment, time treatment}, {{1}, patient},
  {time, treatment, patient}, Sequence @@ fitOptions];
randomSlope = MixedEffectsModelFit[data,
  {1, time, treatment, time treatment}, {{1, time}, patient},
  {time, treatment, patient}, Sequence @@ fitOptions];

categoricalData = ({Boole[#[[1]] == 1.], Boole[#[[1]] == 2.],
  Boole[#[[1]] == 3.], Boole[#[[1]] == 4.], Boole[#[[1]] == 5.],
  #[[2]], #[[3]], #[[4]]} &) /@ data;
categorical = MixedEffectsModelFit[categoricalData,
  {1, v1, v2, v3, v4, v5, treatment, treatment v1, treatment v2,
    treatment v3, treatment v4, treatment v5}, {{1}, patient},
  {v1, v2, v3, v4, v5, treatment, patient}, Sequence @@ fitOptions];

parameterValues[value_] := If[AssociationQ[value], Values[value], value];
summaryRow[name_, fit_, contrast_] := Module[{beta, covariance, estimate, se},
  beta = N@parameterValues@fit["FixedEffects"];
  covariance = N@fit["FixedEffectCovariance"];
  estimate = contrast.beta;
  se = Sqrt[contrast.covariance.contrast];
  {name, estimate, se, fit["LogLikelihood"], fit["ResidualVariance"],
    fit["Converged"], fit["SingularFit"]}
];

rows = {
  summaryRow["Linear visit + random intercept", base, {0., 0., 1., 5.}],
  summaryRow["Linear visit + random intercept and slope", randomSlope,
    {0., 0., 1., 5.}],
  summaryRow["Categorical visit + random intercept", categorical,
    {0., 0., 0., 0., 0., 0., 1., 0., 0., 0., 0., 1.}]
};
validationWriteCSV[
  FileNameJoin[{validationDirectory, "treatment-time-sensitivity.csv"}],
  Prepend[rows, {"Model", "FinalVisitContrast", "FinalVisitSE",
    "LogLikelihood", "ResidualVariance", "Converged", "SingularFit"}]];

Print[InputForm[rows]];
If[And @@ (TrueQ[#[[6]]] & /@ rows), Exit[0], Exit[1]];

testDirectory = DirectoryName[$TestFileName];
packageRoot = DirectoryName[testDirectory];
validationDirectory = FileNameJoin[{packageRoot, "Validation"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[time, treatment, patient];
treatmentTimeData = Rest@validationReadCSV[
  FileNameJoin[{validationDirectory, "Data", "treatment-time-iid.csv"}]];

{treatmentTimeSeconds, treatmentTimeFit} = AbsoluteTiming[
  MixedEffectsModelFit[
    treatmentTimeData, {1, time, treatment, time treatment}, {{1}, patient},
    {time, treatment, patient}, Method -> "REML",
    OptimizationStarts -> 1, OptimizationMethod -> "QuasiNewton",
    MaxIterations -> 240, ProgressReporting -> False]
];

treatmentTimeBeta = N@Values[treatmentTimeFit["FixedEffects"]];
treatmentTimeCovariance = N@treatmentTimeFit["FixedEffectCovariance"];
treatmentTimeContrast = {0., 0., 1., 5.};
treatmentTimeFinalEstimate = treatmentTimeContrast.treatmentTimeBeta;
treatmentTimeFinalSE = Sqrt[
  treatmentTimeContrast.treatmentTimeCovariance.treatmentTimeContrast];
treatmentTimeFinalP = 2. (1. - CDF[NormalDistribution[],
  Abs[treatmentTimeFinalEstimate/treatmentTimeFinalSE]]);

VerificationTest[Head[treatmentTimeFit], MixedEffectsModel,
  TestID -> "treatment-time-fitted-object"]
VerificationTest[TrueQ[treatmentTimeFit["Converged"]], True,
  TestID -> "treatment-time-converged"]
VerificationTest[treatmentTimeSeconds < 30., True,
  TestID -> "treatment-time-runtime"]
VerificationTest[
  Max[Abs[treatmentTimeBeta -
    {10.2988403435488, .362358281008224, -.0974337067243053,
      .30507331788909}]] < 10.^-7,
  True, TestID -> "treatment-time-fixed-effects"]
VerificationTest[
  Abs[First@Flatten[Values[treatmentTimeFit["RandomEffectCovariances"]]] -
    3.66801061619]/3.66801061619 < 5. 10.^-4,
  True, TestID -> "treatment-time-random-variance"]
VerificationTest[
  Abs[treatmentTimeFit["ResidualVariance"] - .335716172667]/.335716172667 <
    5. 10.^-4,
  True, TestID -> "treatment-time-residual-variance"]
VerificationTest[Abs[treatmentTimeFit["LogLikelihood"] + 178.04933323] <
  2. 10.^-4, True, TestID -> "treatment-time-log-likelihood"]
VerificationTest[Abs[treatmentTimeFinalEstimate - 1.42793288272] < 10.^-7,
  True, TestID -> "treatment-time-final-contrast"]
VerificationTest[Abs[treatmentTimeFinalSE - .800402184814] < 2. 10.^-4,
  True, TestID -> "treatment-time-final-standard-error"]
VerificationTest[treatmentTimeFinalP > .05,
  True, TestID -> "treatment-time-cluster-aware-decision"]


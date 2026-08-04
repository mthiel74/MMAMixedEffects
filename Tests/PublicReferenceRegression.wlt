packageRoot = DirectoryName[DirectoryName[$TestFileName]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[days, subject];
sleepLines = Rest@ReadList[FileNameJoin[{packageRoot, "Validation", "Data",
    "sleepstudy.csv"}], String];
sleepData = Function[line, With[{fields = StringSplit[line, ","]},
    {ToExpression[fields[[1]]], StringReplace[fields[[2]], "\"" -> ""],
      ToExpression[fields[[3]]]}]] /@ sleepLines;

{sleepSeconds, sleepFit} = AbsoluteTiming@TimeConstrained[
  MixedEffectsModelFit[sleepData, {1, days}, {{1, days}, subject},
    {days, subject}, Method -> "ML", OptimizationStarts -> 3,
    MaxIterations -> 600], 45., $Aborted];

VerificationTest[Head[sleepFit], MixedEffectsModel,
  TestID -> "sleepstudy-ml-multistart-completes"]
VerificationTest[sleepSeconds < 45., True,
  TestID -> "sleepstudy-ml-performance-bound"]
VerificationTest[Abs[sleepFit["LogLikelihood"] + 875.969672244495] < 10.^-6,
  True, TestID -> "sleepstudy-ml-r-loglikelihood"]
VerificationTest[Max[Abs[Values[sleepFit["FixedEffects"]] -
    {251.405104848485, 10.4672859595961}]] < 10.^-8, True,
  TestID -> "sleepstudy-ml-r-fixed-effects"]
VerificationTest[Max[Abs[Flatten[
    First@Values[sleepFit["RandomEffectCovarianceMatrices"]] -
      {{565.476966143634, 11.0551223903609},
       {11.0551223903609, 32.681785249754}}]]] < .1, True,
  TestID -> "sleepstudy-ml-r-random-covariance"]
VerificationTest[Abs[sleepFit["ResidualVariance"] - 654.945705761507] < .05,
  True, TestID -> "sleepstudy-ml-r-residual-variance"]
VerificationTest[
  sleepFit["Converged"] &&
    sleepFit["ConvergenceReport"]["StartsAttempted"] == 3 &&
    sleepFit["ConvergenceReport"]["StartsSucceeded"] == 3,
  True, TestID -> "sleepstudy-ml-multistart-converged"]

(* nlme::BodyWeight with varPower(~Time), random intercept and slope.  This
   is an identifiable joint test of fixed effects, an unstructured random
   covariance, residual scale, and an estimated heteroscedastic variance
   function.  Reference values are from nlme 3.1-164 under R 4.4.1. *)
ClearAll[time, diet, rat];
Get[FileNameJoin[{packageRoot, "Validation", "ValidationUtilities.wl"}]];
bodyWeightRaw = Rest@validationReadCSV[FileNameJoin[{packageRoot,
    "Validation", "Data", "bodyweight.csv"}]];
bodyWeightData = ({#[[2]], #[[4]], #[[3]], #[[1]]} &) /@ bodyWeightRaw;
bodyWeightBasis = {1, time, Boole[diet == 2], Boole[diet == 3],
  time Boole[diet == 2], time Boole[diet == 3]};
{bodyWeightSeconds, bodyWeightFit} = AbsoluteTiming@TimeConstrained[
  MixedEffectsModelFit[bodyWeightData, bodyWeightBasis, {{1, time}, rat},
    {time, diet, rat}, Method -> "REML", VarianceCovariate -> time,
    VarianceFunction -> <|"Type" -> "Power", "Power" -> Automatic|>,
    OptimizationStarts -> 3, MaxIterations -> 800], 55., $Aborted];

VerificationTest[
  Head[bodyWeightFit] === MixedEffectsModel &&
    Abs[validationParseField["2.5e-13"] - 2.5*^-13] < 10^-25 &&
    Abs[validationParseField["-4.2E+7"] + 4.2*^7] < 10^-6,
  True, TestID -> "bodyweight-varpower-completes-and-csv-exponents-parse"]
VerificationTest[bodyWeightSeconds < 55., True,
  TestID -> "bodyweight-varpower-performance-bound"]
VerificationTest[Max[Abs[Values[bodyWeightFit["FixedEffects"]] -
    {251.908250063454, .353535821761823, 200.197850916737,
     251.18659752076, .617125017115074, .319311362468606}]] < 10.^-4,
  True, TestID -> "bodyweight-varpower-nlme-fixed-effects"]
VerificationTest[Max[Abs[Flatten[
    First@Values[bodyWeightFit["RandomEffectCovarianceMatrices"]] -
      {{1362.20465536959, -1.29583415503582},
       {-1.29583415503582, .0595720666076263}}]]] < .01,
  True, TestID -> "bodyweight-varpower-nlme-random-covariance"]
VerificationTest[Abs[bodyWeightFit["ResidualVariance"] -
    29.8497174692094] < .002, True,
  TestID -> "bodyweight-varpower-nlme-residual-variance"]
VerificationTest[Abs[Lookup[bodyWeightFit["ResidualParameterEstimates"],
    "VarianceFunction.Power"] + .0658053370303582] < 2. 10.^-5,
  True, TestID -> "bodyweight-varpower-nlme-power"]
VerificationTest[Abs[bodyWeightFit["LogLikelihood"] +
    575.266783761217] < 10.^-6, True,
  TestID -> "bodyweight-varpower-nlme-loglikelihood"]
VerificationTest[TrueQ[bodyWeightFit["Converged"]], True,
  TestID -> "bodyweight-varpower-converged"]

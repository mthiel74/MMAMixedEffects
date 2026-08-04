testDirectory = DirectoryName[$TestFileName];
packageRoot = DirectoryName[testDirectory];
Get[FileNameJoin[{packageRoot, "Validation", "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[days, subject];
sleep = Rest@validationReadCSV[FileNameJoin[{packageRoot, "Validation", "Data",
  "sleepstudy.csv"}]];

satFit = TimeConstrained[
  MixedEffectsModelFit[sleep, {1, days}, {{1, days}, subject}, {days, subject},
    Method -> "REML", DegreesOfFreedomMethod -> "Satterthwaite",
    OptimizationStarts -> 1, MaxIterations -> 300], 45., $Failed];
krFit = TimeConstrained[
  MixedEffectsModelFit[sleep, {1, days}, {{1, days}, subject}, {days, subject},
    Method -> "REML", DegreesOfFreedomMethod -> "KenwardRoger",
    OptimizationStarts -> 1, MaxIterations -> 300], 45., $Failed];

sat = If[Head[satFit] === MixedEffectsModel,
  SelectFirst[satFit["ParameterTableEntries"], #Parameter === "days" &, $Failed],
  $Failed];
kr = If[Head[krFit] === MixedEffectsModel,
  SelectFirst[krFit["ParameterTableEntries"], #Parameter === "days" &, $Failed],
  $Failed];

finiteRealQ[value_] := Quiet[TrueQ[NumericQ[N[value]] && Im[N[value]] == 0 &&
  -Infinity < N[value] < Infinity]];

VerificationTest[Head /@ {satFit, krFit},
  {MixedEffectsModel, MixedEffectsModel},
  TestID -> "public-small-sample-reference-models-return"]
VerificationTest[{satFit["DegreesOfFreedomMethod"],
    krFit["DegreesOfFreedomMethod"]}, {"Satterthwaite", "KenwardRoger"},
  TestID -> "public-small-sample-methods-retained"]
VerificationTest[And @@ (# ["Converged"] & /@ {satFit, krFit}), True,
  TestID -> "public-small-sample-reference-models-converged"]
VerificationTest[AssociationQ[sat] && And @@ (finiteRealQ[sat[#]] & /@
    {"DegreesOfFreedom", "Statistic", "PValue"}), True,
  TestID -> "public-satterthwaite-finite"]
VerificationTest[Abs[sat["DegreesOfFreedom"] - 16.9999836337662] < .002 &&
    Abs[sat["Statistic"] - 6.77148148898871] < .002 &&
    Abs[sat["PValue"] - 3.26382456281772 10.^-6] < 2. 10.^-8, True,
  TestID -> "public-satterthwaite-lmertest-reference"]
VerificationTest[AssociationQ[kr] && And @@ (finiteRealQ[kr[#]] & /@
    {"DegreesOfFreedom", "Statistic", "PValue", "FScaling"}), True,
  TestID -> "public-kenward-roger-finite"]
VerificationTest[Abs[kr["DegreesOfFreedom"] - 17.] < .002 &&
    Abs[kr["Statistic"]^2 - 45.8529615557167] < .002 &&
    Abs[kr["PValue"] - 3.26380801821171 10.^-6] < 2. 10.^-8 &&
    Abs[kr["FScaling"] - 1.] < 2. 10.^-6, True,
  TestID -> "public-kenward-roger-pbkrtest-reference"]
VerificationTest[
  kr["AdjustmentDiagnostics"]["DenominatorDegreesOfFreedom"] > 0. &&
    Dimensions[kr["AdjustedCovariance"]] === {2, 2}, True,
  TestID -> "public-kenward-roger-diagnostics"]

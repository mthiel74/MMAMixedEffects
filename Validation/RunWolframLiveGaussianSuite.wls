validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataDirectory = FileNameJoin[{validationDirectory, "Data"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[days, subject, age, rail, batch, plate, sample, cask];

readData[name_String] := Rest@validationReadCSV[FileNameJoin[{dataDirectory, name}]];

SetAttributes[fitChecked, HoldRest];
fitChecked[label_String, expression_] := Module[{time, fit},
  {time, fit} = AbsoluteTiming[expression];
  Print[label, ": ", NumberForm[time, {8, 3}], " s; converged=",
    If[Head[fit] === MixedEffectsModel, fit["Converged"], False]];
  If[Head[fit] =!= MixedEffectsModel, Print[label, " FAILED"]; Exit[2]];
  fit
];

pad[values_List, length_Integer] := PadRight[Take[values, UpTo[length]], length,
  Missing["NotAvailable"]];

covarianceValues[fit_MixedEffectsModel] := Values[fit["RandomEffectCovariances"]];

resultRow[example_, method_, fit_, randomValues_List] := Module[
  {fixed = pad[N@Values[fit["FixedEffects"]], 3], random = pad[N@randomValues, 4]},
  {example, "GaussianLinear", method, Length[fit["Response"]],
    fixed[[1]], fixed[[2]], fixed[[3]], random[[1]], random[[2]],
    random[[3]], random[[4]], fit["ResidualVariance"], fit["LogLikelihood"],
    fit["AIC"], fit["Converged"], fit["SingularFit"]}
];

(* Canonical lme4/nlme/statsmodels examples. *)
sleep = readData["sleepstudy.csv"];
sleepREML = fitChecked["sleepstudy correlated REML",
  MixedEffectsModelFit[sleep, {1, days}, {{1, days}, subject}, {days, subject},
    Method -> "REML", OptimizationStarts -> 3, MaxIterations -> 300]];
sleepML = fitChecked["sleepstudy correlated ML",
  MixedEffectsModelFit[sleep, {1, days}, {{1, days}, subject}, {days, subject},
    Method -> "ML", OptimizationStarts -> 3, MaxIterations -> 300]];
sleepRI = fitChecked["sleepstudy random intercept",
  MixedEffectsModelFit[sleep, {1, days}, {{1}, subject}, {days, subject},
    Method -> "REML", OptimizationStarts -> 3, MaxIterations -> 240]];
sleepIndependent = fitChecked["sleepstudy independent intercept/slope",
  MixedEffectsModelFit[sleep, {1, days}, {{{1}, subject}, {{days}, subject}},
    {days, subject}, Method -> "REML", OptimizationStarts -> 3,
    MaxIterations -> 300]];

orthodont = readData["orthodont.csv"];
orthodontFit = fitChecked["Orthodont correlated intercept/slope",
  MixedEffectsModelFit[orthodont, {1, age}, {{1, age}, subject}, {age, subject},
    Method -> "REML", OptimizationStarts -> 3, MaxIterations -> 300]];

railData = readData["rail.csv"];
railFit = fitChecked["Rail random intercept",
  MixedEffectsModelFit[railData, {1}, {{1}, rail}, {rail}, Method -> "REML",
    OptimizationStarts -> 3, MaxIterations -> 220]];

dyestuff = readData["dyestuff.csv"];
dyestuffFit = fitChecked["Dyestuff random intercept ML",
  MixedEffectsModelFit[dyestuff, {1}, {{1}, batch}, {batch}, Method -> "ML",
    OptimizationStarts -> 3, MaxIterations -> 220]];

penicillin = readData["penicillin.csv"];
penicillinFit = fitChecked["Penicillin crossed effects",
  MixedEffectsModelFit[penicillin, {1}, {{{1}, plate}, {{1}, sample}},
    {plate, sample}, Method -> "REML", OptimizationStarts -> 3,
    MaxIterations -> 300]];

pastes = readData["pastes.csv"];
pastesFit = fitChecked["Pastes nested effects",
  MixedEffectsModelFit[pastes, {1},
    {{{1}, batch}, {{1}, NestedGrouping[batch, cask]}}, {batch, cask},
    Method -> "REML", OptimizationStarts -> 3, MaxIterations -> 300]];

sleepREMLCov = First@covarianceValues[sleepREML];
sleepMLCov = First@covarianceValues[sleepML];
sleepRICov = First@covarianceValues[sleepRI];
sleepIndependentCov = covarianceValues[sleepIndependent];
orthodontCov = First@covarianceValues[orthodontFit];
railCov = First@covarianceValues[railFit];
dyestuffCov = First@covarianceValues[dyestuffFit];
penicillinCov = covarianceValues[penicillinFit];
pastesCov = covarianceValues[pastesFit];

header = {"Example", "ModelClass", "Method", "Observations", "Fixed1",
  "Fixed2", "Fixed3", "Random1Variance", "Random1Covariance",
  "Random1Variance2", "Random2Variance", "ResidualVariance",
  "LogLikelihood", "AIC", "Converged", "SingularFit"};
rows = {
  resultRow["sleepstudy-correlated-reml", "REML", sleepREML,
    {sleepREMLCov[[1, 1]], sleepREMLCov[[1, 2]], sleepREMLCov[[2, 2]]}],
  resultRow["sleepstudy-correlated-ml", "ML", sleepML,
    {sleepMLCov[[1, 1]], sleepMLCov[[1, 2]], sleepMLCov[[2, 2]]}],
  resultRow["sleepstudy-random-intercept", "REML", sleepRI,
    {sleepRICov[[1, 1]]}],
  resultRow["sleepstudy-independent-effects", "REML", sleepIndependent,
    {sleepIndependentCov[[1, 1, 1]], Missing["NotAvailable"],
      Missing["NotAvailable"], sleepIndependentCov[[2, 1, 1]]}],
  resultRow["orthodont-correlated", "REML", orthodontFit,
    {orthodontCov[[1, 1]], orthodontCov[[1, 2]], orthodontCov[[2, 2]]}],
  resultRow["rail-random-intercept", "REML", railFit, {railCov[[1, 1]]}],
  resultRow["dyestuff-random-intercept-ml", "ML", dyestuffFit,
    {dyestuffCov[[1, 1]]}],
  resultRow["penicillin-crossed", "REML", penicillinFit,
    {penicillinCov[[1, 1, 1]], Missing["NotAvailable"],
      Missing["NotAvailable"], penicillinCov[[2, 1, 1]]}],
  resultRow["pastes-nested", "REML", pastesFit,
    {pastesCov[[1, 1, 1]], Missing["NotAvailable"],
      Missing["NotAvailable"], pastesCov[[2, 1, 1]]}]
};

output = FileNameJoin[{validationDirectory, "wolfram-live-gaussian-results.csv"}];
validationWriteCSV[output, Prepend[rows, header]];
Print["Saved ", output];
Print["Source SHA256 ", validationFileSHA256[
  FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]]];
Exit[0];

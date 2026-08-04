validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataDirectory = FileNameJoin[{validationDirectory, "Data"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[days, subject];
sleep = Rest@validationReadCSV[FileNameJoin[{dataDirectory, "sleepstudy.csv"}]];

SetAttributes[fitChecked, HoldRest];
fitChecked[label_String, expression_] := Module[{elapsed, fit},
  {elapsed, fit} = AbsoluteTiming[expression];
  Print[label, ": ", N[elapsed], " s; converged=",
    If[Head[fit] === MixedEffectsModel, fit["Converged"], False]];
  If[Head[fit] =!= MixedEffectsModel, Print[label, " FAILED"]; Exit[2]];
  fit
];

satterthwaiteFit = fitChecked["sleepstudy Satterthwaite",
  MixedEffectsModelFit[sleep, {1, days}, {{1, days}, subject}, {days, subject},
    Method -> "REML", DegreesOfFreedomMethod -> "Satterthwaite",
    OptimizationStarts -> 1, MaxIterations -> 300]];

kenwardRogerFit = fitChecked["sleepstudy Kenward-Roger",
  MixedEffectsModelFit[sleep, {1, days}, {{1, days}, subject}, {days, subject},
    Method -> "REML", DegreesOfFreedomMethod -> "KenwardRoger",
    OptimizationStarts -> 1, MaxIterations -> 300]];

sat = SelectFirst[satterthwaiteFit["ParameterTableEntries"],
  #Parameter === "days" &];
kr = SelectFirst[kenwardRogerFit["ParameterTableEntries"],
  #Parameter === "days" &];

If[!AssociationQ[sat] || !AssociationQ[kr],
  Print["Inference entry extraction failed"]; Exit[3]];

rows = {
  {"sleepstudy-satterthwaite", "DegreesOfFreedom", "Days",
    N[sat["DegreesOfFreedom"]], "Satterthwaite", satterthwaiteFit["Converged"]},
  {"sleepstudy-satterthwaite", "Statistic", "Days",
    N[sat["Statistic"]], "Satterthwaite", satterthwaiteFit["Converged"]},
  {"sleepstudy-satterthwaite", "PValue", "Days",
    N[sat["PValue"]], "Satterthwaite", satterthwaiteFit["Converged"]},
  {"sleepstudy-kenward-roger", "NumeratorDegreesOfFreedom", "Days",
    N[Lookup[kr, "NumeratorDegreesOfFreedom", 1]], "KenwardRoger",
    kenwardRogerFit["Converged"]},
  {"sleepstudy-kenward-roger", "DegreesOfFreedom", "Days",
    N[kr["DegreesOfFreedom"]], "KenwardRoger", kenwardRogerFit["Converged"]},
  {"sleepstudy-kenward-roger", "Statistic", "Days",
    N[kr["Statistic"]^2], "KenwardRoger", kenwardRogerFit["Converged"]},
  {"sleepstudy-kenward-roger", "PValue", "Days",
    N[kr["PValue"]], "KenwardRoger", kenwardRogerFit["Converged"]},
  {"sleepstudy-kenward-roger", "FScaling", "Days",
    N[kr["FScaling"]], "KenwardRoger", kenwardRogerFit["Converged"]}
};

output = FileNameJoin[{validationDirectory, "wolfram-live-inference-results.csv"}];
validationWriteCSV[output, Prepend[rows,
  {"Example", "Quantity", "Name", "Value", "Method", "Converged"}]];
Print["Saved ", output];
Print["Satterthwaite method stored: ", satterthwaiteFit["DegreesOfFreedomMethod"]];
Print["Kenward-Roger method stored: ", kenwardRogerFit["DegreesOfFreedomMethod"]];
Exit[0];

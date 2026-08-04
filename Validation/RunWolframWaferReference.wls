validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataDirectory = FileNameJoin[{validationDirectory, "AdditionalData"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[wafer, site, voltage];
readData[name_String] := Rest@validationReadCSV[
  FileNameJoin[{dataDirectory, name <> ".csv"}]];

newRows = {};
add[quantity_, name_, value_, observations_] := AppendTo[newRows,
  {"wafer-deep-nesting", "GaussianLinear", "REML", observations,
   quantity, name, If[NumericQ[value], N[value], value]}];

waferData = readData["wafer"];
{elapsed, fit} = AbsoluteTiming@MixedEffectsModelFit[waferData,
  {1, voltage, voltage^2},
  {{{1}, wafer}, {{voltage}, wafer}, {{voltage^2}, wafer},
   {{1}, NestedGrouping[wafer, site]},
   {{voltage}, NestedGrouping[wafer, site]},
   {{voltage^2}, NestedGrouping[wafer, site]}},
  {wafer, site, voltage}, Method -> "REML", OptimizationStarts -> 3,
  OptimizationMethod -> "QuasiNewton", MaxIterations -> 600,
  ProgressReporting -> False];

If[Head[fit] =!= MixedEffectsModel,
  Print["Focused Wafer fit failed."]; Exit[1]];
n = Length[fit["Response"]];
fixed = N@Values[fit["FixedEffects"]];
Do[add["FixedEffect", "beta" <> ToString[i], fixed[[i]], n],
  {i, Length[fixed]}];
covariances = Values[fit["RandomEffectCovariances"]];
Do[matrix = N[covariances[[g]]];
  Do[add["RandomCovariance", "Random" <> ToString[g] <> "[" <>
      ToString[i] <> "," <> ToString[j] <> "]", matrix[[i, j]], n],
    {i, Length[matrix]}, {j, Length[matrix]}], {g, Length[covariances]}];
add["ResidualVariance", "Residual", fit["ResidualVariance"], n];
fittedValues = Take[N@fit["ConditionalPredictedResponse"], UpTo[5]];
Do[add["FittedResponse", "row" <> ToString[i], fittedValues[[i]], n],
  {i, Length[fittedValues]}];
add["LogLikelihood", "logLik", fit["LogLikelihood"], n];
add["AIC", "AIC", fit["AIC"], n];
add["BIC", "BIC", fit["BIC"], n];
add["Converged", "Converged", fit["Converged"], n];
add["SingularFit", "SingularFit", fit["SingularFit"], n];

output = FileNameJoin[{validationDirectory,
  "wolfram-additional-reference-results.csv"}];
raw = validationReadCSV[output];
header = First[raw]; existing = Rest[raw];
combined = Join[Select[existing, First[#] =!= "wafer-deep-nesting" &], newRows];
validationWriteCSV[output, Prepend[combined, header]];
Print["Wafer focused replacement: ", NumberForm[elapsed, {9, 3}],
  " s; converged=", fit["Converged"], "; singular=", fit["SingularFit"]];
Print["Wafer convergence report: ", InputForm[fit["ConvergenceReport"]]];
If[TrueQ[fit["Converged"]], Exit[0], Exit[1]];

validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
dataFile = FileNameJoin[{validationDirectory, "Data", "treatment-time-iid.csv"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[time, centeredTime, treatment, patient];
data = Rest@validationReadCSV[dataFile];
WriteString["stdout", "Treatment-time Wolfram reference: hashing data\n"];
dataMD5 = IntegerString[FileHash[dataFile, "MD5"], 16, 32];
WriteString["stdout", "Treatment-time Wolfram reference: fitting naive model\n"];
naiveX = N@({1., #[[1]], #[[2]], #[[1]] #[[2]]} & /@ data);
naiveResponse = N@data[[All, 4]];
naiveBeta = LeastSquares[naiveX, naiveResponse];
naiveResiduals = naiveResponse - naiveX.naiveBeta;
naiveResidualVariance = Total[naiveResiduals^2]/
  (Length[naiveResponse] - Length[naiveBeta]);
naiveCovariance = naiveResidualVariance Inverse[Transpose[naiveX].naiveX];

fitOptions = {Method -> "REML", OptimizationStarts -> 1,
  OptimizationMethod -> "QuasiNewton", MaxIterations -> 240,
  ProgressReporting -> False};
WriteString["stdout", "Treatment-time Wolfram reference: fitting mixed model\n"];
{elapsed, mixed} = AbsoluteTiming[MixedEffectsModelFit[
  data, {1, time, treatment, time treatment}, {{1}, patient},
  {time, treatment, patient}, Sequence @@ fitOptions]];

If[Head[mixed] =!= MixedEffectsModel,
  Print["Treatment-by-time fit did not return a MixedEffectsModel."];
  Exit[2]
];

parameterValues[value_] := If[AssociationQ[value], Values[value], value];
mixedBeta = N[parameterValues@mixed["FixedEffects"]];
mixedCovariance = N[mixed["FixedEffectCovariance"]];
randomVariance = First@Flatten[Values[mixed["RandomEffectCovariances"]]];

contrast[visit_] := {0., 0., 1., N[visit]};
contrastSummary[beta_, covariance_, visit_] := Module[{c, estimate, se},
  c = contrast[visit];
  estimate = c.beta;
  se = Sqrt[c.covariance.c];
  <|"Estimate" -> estimate, "SE" -> se,
    "PValue" -> 2. (1. - CDF[NormalDistribution[], Abs[estimate/se]])|>
];

naiveContrasts = contrastSummary[naiveBeta, naiveCovariance, #] & /@ Range[0, 5];
mixedContrasts = contrastSummary[mixedBeta, mixedCovariance, #] & /@ Range[0, 5];
interactionSE = Sqrt[mixedCovariance[[4, 4]]];
interactionP = 2. (1. - CDF[NormalDistribution[],
  Abs[mixedBeta[[4]]/interactionSE]]);

fixedCovarianceFields = Association@Flatten@Table[
  ("FixedCovariance" <> ToString[i] <> ToString[j]) ->
    mixedCovariance[[i, j]], {i, 4}, {j, 4}];
contrastFields = Association@Flatten@Table[{
  ("Visit" <> ToString[visit] <> "Contrast") ->
    mixedContrasts[[visit + 1, "Estimate"]],
  ("Visit" <> ToString[visit] <> "SE") ->
    mixedContrasts[[visit + 1, "SE"]]}, {visit, 0, 5}];

row = Join[
  <|"Implementation" -> "Wolfram", "ImplementationVersion" -> $Version,
    "Method" -> "REML", "DataMD5" -> dataMD5,
    "FixedIntercept" -> mixedBeta[[1]], "FixedTime" -> mixedBeta[[2]],
    "FixedTreatment" -> mixedBeta[[3]],
    "FixedTreatmentTime" -> mixedBeta[[4]]|>,
  fixedCovarianceFields,
  <|"InteractionSE" -> interactionSE,
    "InteractionLowerNormal" -> mixedBeta[[4]] - 1.96 interactionSE,
    "InteractionUpperNormal" -> mixedBeta[[4]] + 1.96 interactionSE,
    "InteractionPValueNormal" -> interactionP|>,
  contrastFields,
  <|"RandomInterceptVariance" -> randomVariance,
    "ResidualVariance" -> mixed["ResidualVariance"],
    "LogLikelihood" -> mixed["LogLikelihood"],
    "FinalVisitContrast" -> Last[mixedContrasts]["Estimate"],
    "FinalVisitSE" -> Last[mixedContrasts]["SE"],
    "FinalVisitPValue" -> Last[mixedContrasts]["PValue"],
    "Converged" -> mixed["Converged"], "ElapsedSeconds" -> elapsed|>
];
validationWriteCSV[
  FileNameJoin[{validationDirectory, "treatment-time-wolfram.csv"}],
  {Keys[row], Values[row]}];

naiveRow = Join[
  <|"Implementation" -> "Wolfram-row-independent-OLS",
    "FixedIntercept" -> naiveBeta[[1]], "FixedTime" -> naiveBeta[[2]],
    "FixedTreatment" -> naiveBeta[[3]],
    "FixedTreatmentTime" -> naiveBeta[[4]]|>,
  Association@Flatten@Table[{
    ("Visit" <> ToString[visit] <> "Contrast") ->
      naiveContrasts[[visit + 1, "Estimate"]],
    ("Visit" <> ToString[visit] <> "SE") ->
      naiveContrasts[[visit + 1, "SE"]]}, {visit, 0, 5}],
  <|"FinalVisitContrast" -> Last[naiveContrasts]["Estimate"],
    "FinalVisitSE" -> Last[naiveContrasts]["SE"],
    "FinalVisitPValue" -> Last[naiveContrasts]["PValue"]|>
];
validationWriteCSV[
  FileNameJoin[{validationDirectory, "treatment-time-naive.csv"}],
  {Keys[naiveRow], Values[naiveRow]}];

WriteString["stdout", "Treatment-time Wolfram reference: computing contrast inference\n"];
Get[FileNameJoin[{validationDirectory,
  "TreatmentTimeInferenceFromStoredFit.wl"}]];
WriteString["stdout", "Treatment-time Wolfram reference: complete\n"];

Print[InputForm[row]];
Print["Naive final-visit contrast: ",
  InputForm[Values@KeyTake[Last[naiveContrasts], {"Estimate", "SE", "PValue"}]]];
Print[InputForm[storedInferenceRows]];
If[TrueQ[mixed["Converged"]] && TrueQ[treatmentTimeInferenceSucceeded],
  Exit[0], Exit[1]];

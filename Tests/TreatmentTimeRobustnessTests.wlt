testDirectory = DirectoryName[$TestFileName];
packageRoot = DirectoryName[testDirectory];
validationDirectory = FileNameJoin[{packageRoot, "Validation"}];
dataFile = FileNameJoin[{validationDirectory, "Data", "treatment-time-iid.csv"}];
Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[time, centeredTime, treatment, patient];
robustnessData = Rest@validationReadCSV[dataFile];
robustnessOptions = {Method -> "REML", OptimizationStarts -> 1,
  OptimizationMethod -> "QuasiNewton", MaxIterations -> 300,
  ProgressReporting -> False};
robustnessFit = MixedEffectsModelFit[robustnessData,
  {1, time, treatment, time treatment}, {{1}, patient},
  {time, treatment, patient}, Sequence @@ robustnessOptions];
reverseFit = MixedEffectsModelFit[Reverse[robustnessData],
  {1, time, treatment, time treatment}, {{1}, patient},
  {time, treatment, patient}, Sequence @@ robustnessOptions];
relabeledData = robustnessData /. value_String :>
  "Q" <> StringDrop[value, 1];
relabeledFit = MixedEffectsModelFit[relabeledData,
  {1, time, treatment, time treatment}, {{1}, patient},
  {time, treatment, patient}, Sequence @@ robustnessOptions];
centeredData = ({#[[1]] - 5., #[[2]], #[[3]], #[[4]]} &) /@ robustnessData;
centeredFit = MixedEffectsModelFit[centeredData,
  {1, centeredTime, treatment, centeredTime treatment}, {{1}, patient},
  {centeredTime, treatment, patient}, Sequence @@ robustnessOptions];

missingData = ReplacePart[robustnessData, {8, 4} -> Missing["PlannedMissing"]];
missingFit = MixedEffectsModelFit[missingData,
  {1, time, treatment, time treatment}, {{1}, patient},
  {time, treatment, patient}, Sequence @@ robustnessOptions,
  MissingDataMethod -> "Exclude"];
manualCompleteCaseFit = MixedEffectsModelFit[Delete[missingData, 8],
  {1, time, treatment, time treatment}, {{1}, patient},
  {time, treatment, patient}, Sequence @@ robustnessOptions];

parameterVector[fit_] := N@Values[fit["FixedEffects"]];
baseBeta = parameterVector[robustnessFit];
baseCovariance = N@robustnessFit["FixedEffectCovariance"];
visitContrasts = Table[{0., 0., 1., N[visit]}, {visit, 0, 5}];
visitEstimates = #.baseBeta & /@ visitContrasts;
visitSEs = Sqrt[#.baseCovariance.#] & /@ visitContrasts;

BlockRandom[
  SeedRandom[6, Method -> "MersenneTwister"];
  generatedPatientIntercepts = RandomVariate[NormalDistribution[0., 2.2], 24];
  generatedIIDErrors = RandomVariate[NormalDistribution[0., .55], {24, 6}];
];
regeneratedData = Flatten[Table[With[{tr = Boole[OddQ[i]]},
  Table[{N[t], tr, "P" <> IntegerString[i, 10, 2],
    N[10. + .35 t - .20 tr + .30 tr t + generatedPatientIntercepts[[i]] +
      generatedIIDErrors[[i, t + 1]]]}, {t, 0, 5}]], {i, 24}], 1];
lagCorrelation = Correlation[Flatten[generatedIIDErrors[[All, 1 ;; 5]]],
  Flatten[generatedIIDErrors[[All, 2 ;; 6]]]];

comparisonSummary = Quiet@Import[
  FileNameJoin[{validationDirectory, "treatment-time-summary.json"}],
  "RawJSON"];
sensitivityRows = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, "treatment-time-sensitivity.csv"}]];
inferenceComparison = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory,
    "treatment-time-inference-comparison.csv"}]];

VerificationTest[
  Dimensions[robustnessData] === {144, 4} &&
    Sort[Length /@ GatherBy[robustnessData, #[[3]] &]] === ConstantArray[6, 24] &&
    Counts[DeleteDuplicates /@ (#[[All, 2]] & /@
      GatherBy[robustnessData, #[[3]] &])] === <|{1} -> 12, {0} -> 12|>,
  True, TestID -> "treatment-time-robustness-balanced-patient-assignment"]

VerificationTest[
  Max[Abs[Flatten[regeneratedData[[All, {1, 2, 4}]] -
      robustnessData[[All, {1, 2, 4}]]]]] < 10.^-12 &&
    regeneratedData[[All, 3]] === robustnessData[[All, 3]] &&
    IntegerString[FileHash[dataFile, "MD5"], 16, 32] ===
      "b3c56d4ca1cfc0adb894aea34d9b567e" && Abs[lagCorrelation] < .2,
  True, TestID -> "treatment-time-robustness-seeded-iid-regeneration"]

VerificationTest[
  TrueQ[reverseFit["Converged"]] &&
    Max[Abs[parameterVector[reverseFit] - baseBeta]] < 10.^-7 &&
    Abs[reverseFit["LogLikelihood"] - robustnessFit["LogLikelihood"]] < 10.^-6,
  True, TestID -> "treatment-time-robustness-row-order-invariance"]

VerificationTest[
  TrueQ[relabeledFit["Converged"]] &&
    Max[Abs[parameterVector[relabeledFit] - baseBeta]] < 10.^-7 &&
    Abs[relabeledFit["LogLikelihood"] - robustnessFit["LogLikelihood"]] < 10.^-6,
  True, TestID -> "treatment-time-robustness-group-label-invariance"]

VerificationTest[With[{centeredBeta = parameterVector[centeredFit],
    transformed = {baseBeta[[1]] + 5. baseBeta[[2]], baseBeta[[2]],
      baseBeta[[3]] + 5. baseBeta[[4]], baseBeta[[4]]}},
  TrueQ[centeredFit["Converged"]] &&
    Max[Abs[centeredBeta - transformed]] < 10.^-6 &&
    Abs[Sqrt[centeredFit["FixedEffectCovariance"][[3, 3]]] - Last[visitSEs]] <
      2. 10.^-4],
  True, TestID -> "treatment-time-robustness-time-centering-invariance"]

VerificationTest[
  Max[Abs[visitEstimates - Table[baseBeta[[3]] + visit baseBeta[[4]],
      {visit, 0, 5}]]] < 10.^-12 && Min[visitSEs] > 0. &&
    Last[visitEstimates] > 0.,
  True, TestID -> "treatment-time-robustness-six-visit-contrasts"]

VerificationTest[
  AssociationQ[comparisonSummary] && comparisonSummary["passed"] === 2 &&
    comparisonSummary["inference_passed"] === 4 &&
    comparisonSummary["failed"] === {} &&
    comparisonSummary["inference_failed"] === {} &&
    comparisonSummary["data_md5"] ===
      IntegerString[FileHash[dataFile, "MD5"], 16, 32],
  True, TestID -> "treatment-time-robustness-full-cross-library-gate"]

VerificationTest[
  Length[sensitivityRows] === 3 &&
    And @@ (TrueQ[#["Converged"]] && !TrueQ[#["SingularFit"]] & /@
      sensitivityRows) &&
    Max[Abs[Lookup[sensitivityRows, "FinalVisitContrast"] -
      {1.42793288272, 1.42793288272, 1.31300605565}]] < 2. 10.^-4,
  True, TestID -> "treatment-time-robustness-sensitivity-models"]

VerificationTest[
  TrueQ[missingFit["Converged"]] && TrueQ[manualCompleteCaseFit["Converged"]] &&
    missingFit["ExcludedRowIndices"] === {8} &&
    Max[Abs[parameterVector[missingFit] -
      parameterVector[manualCompleteCaseFit]]] < 10.^-7 &&
    Abs[missingFit["LogLikelihood"] - manualCompleteCaseFit["LogLikelihood"]] <
      10.^-6,
  True, TestID -> "treatment-time-robustness-explicit-missing-exclusion"]

VerificationTest[
  Length[inferenceComparison] === 4 &&
    And @@ (TrueQ[#["Pass"]] & /@ inferenceComparison) &&
    Sort[DeleteDuplicates@Lookup[inferenceComparison, "Method"]] ===
      {"KenwardRoger", "Satterthwaite"} &&
    Sort[DeleteDuplicates@Lookup[inferenceComparison, "Parameter"]] ===
      {"FinalVisit", "Interaction"},
  True, TestID -> "treatment-time-robustness-small-sample-r-agreement"]

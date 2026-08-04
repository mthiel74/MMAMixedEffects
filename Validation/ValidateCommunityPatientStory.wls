validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[time, treatment, patient];
patientData = Flatten[Table[With[{tr = Boole[OddQ[i]]},
  Table[{N[t], tr, "P" <> IntegerString[i, 10, 2],
    N[10. + .35 t + .8 tr + 2.2 Sin[1.33 i] +
      .55 Sin[.91 i + 1.17 t]]}, {t, 0, 5}]], {i, 24}], 1];

naive = LinearModelFit[patientData[[All, {1, 2, 4}]],
  {1, time, treatment}, {time, treatment}];
mixed = MixedEffectsModelFit[patientData, {1, time, treatment},
  {{1}, patient}, {time, treatment, patient}, Method -> "REML",
  ProgressReporting -> False];

naiveTable = naive["ParameterTableEntries"];
mixedBeta = N@Values[mixed["FixedEffects"]];
mixedSE = Sqrt[Diagonal[N@mixed["FixedEffectCovariance"]]];
mixedP = 2 (1 - CDF[NormalDistribution[], Abs[mixedBeta/mixedSE]]);

result = <|
  "NaiveTreatmentEstimate" -> N[naiveTable[[3, 1]]],
  "NaiveTreatmentSE" -> N[naiveTable[[3, 2]]],
  "NaiveTreatmentPValue" -> N[naiveTable[[3, 4]]],
  "MixedTreatmentEstimate" -> mixedBeta[[3]],
  "MixedTreatmentSE" -> mixedSE[[3]],
  "MixedTreatmentPValue" -> mixedP[[3]],
  "MixedConverged" -> mixed["Converged"],
  "MixedSingularFit" -> mixed["SingularFit"],
  "MixedWarnings" -> mixed["Warnings"]
|>;

Export[FileNameJoin[{validationDirectory, "community-patient-story.json"}],
  result, "RawJSON"];
Print[InputForm[result]];
If[TrueQ[mixed["Converged"]], Exit[0], Exit[1]];

(* Reconstruct small-sample contrast inference from the stored native REML fit.
   This avoids refitting an identical covariance model merely to center time. *)
If[!ValueQ[validationDirectory],
  validationDirectory = DirectoryName[ExpandFileName[$InputFileName]]];
If[!ValueQ[packageRoot], packageRoot = DirectoryName[validationDirectory]];
If[!NameQ["validationReadCSV"],
  Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]]];
If[!NameQ["MMAMixedEffects`Private`remlExpectedInformation"],
  Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]]];

storedData = Rest@validationReadCSV[FileNameJoin[{validationDirectory,
  "Data", "treatment-time-iid.csv"}]];
storedRows = validationRowsAsAssociations@validationReadCSV[
  FileNameJoin[{validationDirectory, "treatment-time-wolfram.csv"}]];
treatmentTimeInferenceSucceeded = False;

If[Length[storedRows] == 1,
  stored = First[storedRows];
  storedBeta = N@Lookup[stored, {"FixedIntercept", "FixedTime",
    "FixedTreatment", "FixedTreatmentTime"}];
  storedCovariance = N@Table[
    stored["FixedCovariance" <> ToString[i] <> ToString[j]],
    {i, 4}, {j, 4}];
  storedX = N@({1., #[[1]], #[[2]], #[[1]] #[[2]]} & /@ storedData);
  storedLevels = DeleteDuplicates[storedData[[All, 3]]];
  storedLevelIndex = AssociationThread[storedLevels, Range[Length[storedLevels]]];
  storedZ = Normal@SparseArray[
    Table[{row, storedLevelIndex[storedData[[row, 3]]]} -> 1.,
      {row, Length[storedData]}],
    {Length[storedData], Length[storedLevels]}];
  storedRandomDerivative = storedZ.Transpose[storedZ];
  storedResidualDerivative = IdentityMatrix[Length[storedData]];
  storedDerivatives = {storedRandomDerivative, storedResidualDerivative};
  storedV = N[stored["RandomInterceptVariance"] storedRandomDerivative +
    stored["ResidualVariance"] storedResidualDerivative];
  (* V is positive definite.  Factor it once and reuse the solve in the
     Satterthwaite and Kenward-Roger calculations instead of repeatedly
     eigendecomposing the same 144 by 144 matrix. *)
  storedVInverse = LinearSolve[storedV, IdentityMatrix[Length[storedData]]];
  storedA = storedVInverse.storedX.storedCovariance;
  storedPhiDerivatives = Map[
    MMAMixedEffects`Private`inferenceSymmetrize[
      Transpose[storedA].#.storedA] &, storedDerivatives];
  storedP = MMAMixedEffects`Private`inferenceSymmetrize[
    storedVInverse - storedVInverse.storedX.storedCovariance.
      Transpose[storedX].storedVInverse];
  storedInformation = Table[.5 Tr[storedP.storedDerivatives[[i]].storedP.
      storedDerivatives[[j]]], {i, Length[storedDerivatives]},
    {j, Length[storedDerivatives]}];
  storedVarianceCovariance =
    MMAMixedEffects`Private`inferencePseudoInverse[storedInformation];

  storedTT = storedVInverse.storedX;
  storedHH = Map[#.storedVInverse &, storedDerivatives];
  storedOO = Map[#.storedX &, storedHH];
  storedPList = Map[MMAMixedEffects`Private`inferenceSymmetrize[
      -Transpose[#].storedTT] &, storedOO];
  storedQ[i_, j_] := Transpose[storedOO[[i]]].storedVInverse.storedOO[[j]];
  storedKTrace = Table[Total[Flatten[Transpose[storedHH[[i]]] storedHH[[j]]]],
    {i, Length[storedDerivatives]}, {j, Length[storedDerivatives]}];
  storedIE2 = Table[storedKTrace[[i, j]] -
      2. Total[Flatten[storedCovariance storedQ[i, j]]] +
      Total[Flatten[(storedCovariance.storedPList[[i]])
        (storedPList[[j]].storedCovariance)]],
    {i, Length[storedDerivatives]}, {j, Length[storedDerivatives]}];
  storedIE2 = MMAMixedEffects`Private`inferenceSymmetrize[storedIE2];
  storedW = 2. MMAMixedEffects`Private`inferencePseudoInverse[storedIE2];
  storedU = Sum[storedW[[i, j]] (storedQ[i, j] -
      storedPList[[i]].storedCovariance.storedPList[[j]]),
    {i, Length[storedDerivatives]}, {j, Length[storedDerivatives]}];
  storedAdjustedCovariance = MMAMixedEffects`Private`inferenceSymmetrize[
    storedCovariance + 2. storedCovariance.storedU.storedCovariance];

  storedInference["Satterthwaite", c_] :=
    MMAMixedEffects`Private`satterthwaiteInference[
      storedBeta, storedCovariance, storedVarianceCovariance,
      storedPhiDerivatives, c];
  storedInference["KenwardRoger", c_] := Module[
    {moments, estimate, se, df, statistic, p, interval},
    moments = MMAMixedEffects`Private`kenwardRogerMoments[
      storedCovariance, storedPList, storedW, c];
    estimate = c.storedBeta;
    se = Sqrt[c.storedAdjustedCovariance.c];
    df = moments["DenominatorDegreesOfFreedom"];
    statistic = estimate/se;
    p = 2. MMAMixedEffects`Private`inferenceSurvivalT[Abs[statistic], df];
    interval = MMAMixedEffects`Private`inferenceConfidenceIntervals[
      estimate, se, df, .95];
    <|"Method" -> "KenwardRoger", "Estimate" -> estimate,
      "StandardError" -> se, "DenominatorDegreesOfFreedom" -> df,
      "PValue" -> p, "ConfidenceInterval" -> interval|>
  ];
  storedSpecifications = {
    {"FinalVisit", {0., 0., 1., 5.}},
    {"Interaction", {0., 0., 0., 1.}}
  };
  storedInferenceRows = Flatten[Table[
    With[{label = specification[[1]], c = specification[[2]]},
      With[{item = storedInference[method, c]},
        {method, label, item["Estimate"], item["StandardError"],
          item["DenominatorDegreesOfFreedom"], item["PValue"],
          First[item["ConfidenceInterval"]], Last[item["ConfidenceInterval"]],
          item =!= $Failed}]],
    {method, {"Satterthwaite", "KenwardRoger"}},
    {specification, storedSpecifications}], 1];
  validationWriteCSV[
    FileNameJoin[{validationDirectory,
      "treatment-time-inference-wolfram.csv"}],
    Prepend[storedInferenceRows, {"Method", "Parameter", "Estimate", "SE",
      "DF", "PValue", "Lower", "Upper", "Converged"}]];
  treatmentTimeInferenceSucceeded =
    And @@ (TrueQ[#[[-1]]] & /@ storedInferenceRows);
];

(* Regression tests for the performance fast paths and the input-handling
   hardening.  Each fast path is compared with the reference path it replaces. *)
htRoot = DirectoryName[DirectoryName[ExpandFileName[
  If[StringQ[$TestFileName] && $TestFileName =!= "", $TestFileName, $InputFileName]]]];
Get[FileNameJoin[{htRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[t, subject, age, tree, asym, xmid, scal, htUnset];
htPrivate[name_String] := Symbol["MMAMixedEffects`Private`" <> name];

htData = Flatten[Table[
  {N[k], "s" <> ToString[g], N[1.5 + .35 g + .7 k + .2 Sin[3. g k] + .05 (-1)^k]},
  {g, 1, 6}, {k, 1, 5}], 1];
htFit[opts___] := MixedEffectsModelFit[htData, {1, t}, {{1}, subject}, {t, subject},
  OptimizationStarts -> 1, ProgressReporting -> False, opts];

(* ---- documented list specifications with Automatic are estimated ---- *)
htListAR = htFit[ResidualCorrelation -> {"AR1", Automatic}, ResidualGrouping -> subject,
  ResidualCovariate -> t];
htAssocAR = htFit[ResidualCorrelation -> <|"Type" -> "AR1"|>, ResidualGrouping -> subject,
  ResidualCovariate -> t];
VerificationTest[Head[htListAR] === MixedEffectsModel &&
    KeyExistsQ[htListAR["ResidualParameterEstimates"], "ResidualCorrelation.Phi"], True,
  TestID -> "hardening-ar1-list-automatic-is-estimated"]
VerificationTest[
  Abs[htListAR["ResidualParameterEstimates"]["ResidualCorrelation.Phi"] -
      htAssocAR["ResidualParameterEstimates"]["ResidualCorrelation.Phi"]] < 10.^-8, True,
  TestID -> "hardening-ar1-list-equals-association-form"]
htListPower = htFit[VarianceFunction -> {"Power", Automatic}, VarianceCovariate -> t];
VerificationTest[Head[htListPower] === MixedEffectsModel &&
    KeyExistsQ[htListPower["ResidualParameterEstimates"], "VarianceFunction.Power"], True,
  TestID -> "hardening-power-list-automatic-is-estimated"]
VerificationTest[
  htPrivate["gaussianResidualCorrelationMatrix"][<|"Type" -> "AR1", "Phi" -> 0.|>, Range[4]],
  N[IdentityMatrix[4]], TestID -> "hardening-ar1-zero-correlation-is-identity"]
VerificationTest[
  htPrivate["gaussianResidualCorrelationMatrix"][<|"Type" -> "AR1", "Phi" -> -.4|>, {1, 2, 4}],
  {{1., -.4, -.064}, {-.4, 1., .16}, {-.064, .16, 1.}},
  SameTest -> (Max[Abs[#1 - #2]] < 10.^-14 &), TestID -> "hardening-ar1-vectorised-values"]

(* ---- argument handling ---- *)
VerificationTest[Block[{t = 3.}, htFit[]], $Failed, {MixedEffectsModelFit::varval},
  TestID -> "hardening-variable-with-value-is-rejected"]
VerificationTest[
  MixedEffectsModelFit[htData, {1, t}, {{1}, subject}, {t, subject, t}], $Failed,
  {MixedEffectsModelFit::vardup}, TestID -> "hardening-duplicate-variable-is-rejected"]
VerificationTest[
  Quiet[Check[MixedEffectsModelFit[htData, {1, t}]; "silent", "message",
    MixedEffectsModelFit::args]], "message",
  TestID -> "hardening-unmatched-call-reports-a-message"]
VerificationTest[
  Quiet[Check[htFit[WorkingPrecision -> 30]; "silent", "message",
    MixedEffectsModelFit::wprec]], "message",
  TestID -> "hardening-unsupported-working-precision-is-reported"]

(* ---- interruption and namespace hygiene ---- *)
htCount = 0;
VerificationTest[
  CheckAbort[htFit[EvaluationMonitor :> (If[++htCount == 3, Abort[]])], "aborted"],
  "aborted", TestID -> "hardening-abort-propagates-out-of-the-optimizer"]
VerificationTest[htCount, 3, TestID -> "hardening-no-evaluations-after-abort"]
htFit[];
VerificationTest[
  Names[$Context <> "mixedParameter*"] === {} &&
    Names[$Context <> "residualBlockFailure*"] === {}, True,
  TestID -> "hardening-no-symbols-left-in-caller-context"]

(* ---- diagonal residual fast path equals the dense reference path ---- *)
htGroups = htData[[All, 2]]; htN = Length[htData];
htScales = N[1. + .1 Range[htN]/htN]; htWeights = N[1. + Mod[Range[htN], 3]];
htDiagonal = htPrivate["gaussianResidualBlocks"][None, htGroups, Automatic, .7,
  htScales, htWeights];
htDense = htPrivate["gaussianResidualBlocks"][<|"Type" -> "CompoundSymmetry", "Rho" -> 0.|>,
  htGroups, Automatic, .7, htScales, htWeights];
htX = Transpose[{ConstantArray[1., htN], htData[[All, 1]]}]; htY = htData[[All, 3]];
htZ = htPrivate["gaussianSparseRandomDesign"][ConstantArray[{1.}, htN], htGroups]["DesignMatrix"];
htLambda = htPrivate["gaussianLambdaFromTheta"][{.8}, 1, 6];
htObjective[blocks_, reml_] := htPrivate["gaussianWhitenedObjective"][htX, htY, htZ,
  htLambda, blocks, reml, False];
VerificationTest[ListQ[htDiagonal["DiagonalStandardDeviations"]] &&
    htDense["DiagonalStandardDeviations"] === None, True,
  TestID -> "hardening-diagonal-path-selected-only-for-independent-residuals"]
VerificationTest[
  Max[Abs[htObjective[htDiagonal, #]["NegativeLogLikelihood"] -
      htObjective[htDense, #]["NegativeLogLikelihood"]] & /@ {True, False}] < 10.^-10 &&
    Max[Abs[htObjective[htDiagonal, True]["Beta"] - htObjective[htDense, True]["Beta"]]] < 10.^-10 &&
    Abs[htDiagonal["LogDeterminant"] - htDense["LogDeterminant"]] < 10.^-10, True,
  TestID -> "hardening-diagonal-path-equals-dense-path"]
VerificationTest[
  Max[Abs[Flatten[Normal[htPrivate["gaussianBlockWhiten"][htZ, htDense]] -
      htPrivate["gaussianBlockWhiten"][Normal[htZ], htDense]]]] < 10.^-12 &&
    Max[Abs[Flatten[Normal[htPrivate["gaussianBlockWhiten"][htZ, htDiagonal]] -
      htPrivate["gaussianBlockWhiten"][Normal[htZ], htDense]]]] < 10.^-12, True,
  TestID -> "hardening-sparse-whitening-equals-dense-whitening"]

(* ---- array validators accept and reject what the elementwise test does ---- *)
VerificationTest[
  {htPrivate["geRealVectorQ"][{1, 2.5, Pi}], htPrivate["geRealVectorQ"][{1., "a"}],
   htPrivate["geRealVectorQ"][{1., Indeterminate}], htPrivate["geRealVectorQ"][{1., Infinity}],
   htPrivate["geRealVectorQ"][{1., 2. + I}], htPrivate["geRealMatrixQ"][{{1., 2.}, {3.}}],
   htPrivate["geRealMatrixQ"][SparseArray[{{1., 0.}, {0., 2.}}]],
   htPrivate["geRealMatrixQ"][SparseArray[{{1., 0.}, {0., htUnset}}]]},
  {True, False, False, False, False, False, True, False},
  TestID -> "hardening-array-validators"]

(* ---- vectorised likelihood equals the elementwise reference ---- *)
htY2 = {0., 1., 3., 2., 5.}; htMu = {.4, 1.2, 2.5, 2.2, 4.1}; htW = {1., 2., 0., 1., .5};
htLL[family_, y_, mu_, phi_, trials_] := {
  htPrivate["geLogLikelihoodVectorized"][family, y, mu, phi, htW, trials],
  Total[MapThread[htPrivate["geLogDensity"][family, #1, #2, phi, #3, #4] &,
    {y, mu, htW, trials}]]};
VerificationTest[
  Max[Abs[Subtract @@ #] & /@ {
    htLL["Poisson", htY2, htMu, 1., {1, 1, 1, 1, 1}],
    htLL["Gaussian", htY2, htMu, 1.7, {1, 1, 1, 1, 1}],
    htLL["Binomial", htY2, {.1, .3, .5, .4, .8}, 1., {3, 4, 6, 5, 6}],
    htLL["Gamma", htY2 + .5, htMu, .6, {1, 1, 1, 1, 1}],
    htLL["InverseGaussian", htY2 + .5, htMu, .6, {1, 1, 1, 1, 1}]}] < 10.^-11, True,
  TestID -> "hardening-vectorised-likelihood-equals-elementwise"]
VerificationTest[
  htPrivate["geLogLikelihoodVectorized"]["Poisson", htY2, htMu, 1., {1., -1., 1., 1., 1.},
    {1, 1, 1, 1, 1}], None, TestID -> "hardening-vectorised-likelihood-defers-on-negative-weight"]

(* ---- vectorised nonlinear evaluation equals the per-observation path ---- *)
htRows = Flatten[Table[{N[a], "tr" <> ToString[g]}, {g, 3}, {a, {100, 400, 700, 1000, 1300}}], 1];
htRules = Thread[{age, tree} -> #] & /@ htRows;
htCompiled = htPrivate["nleCompileModel"][asym/(1. + Exp[(xmid - age)/scal]),
  {asym, xmid, scal}, htRules];
htDesign = htPrivate["nleRandomParameterDesign"][{asym, xmid, scal},
  {<|"Parameters" -> {asym}, "GroupIndex" -> Flatten[Table[g, {g, 3}, {5}]], "GroupCount" -> 3|>},
  Length[htRows]];
htEvaluate[flag_] := Block[{MMAMixedEffects`Private`$nleUseVectorizedEvaluation = flag},
  htPrivate["nleEvaluateCompiled"][htCompiled, {190., 720., 340.}, {.3, -.2, .5},
    htDesign["ObservationParameterDesign"], Automatic, True]];
VerificationTest[AssociationQ[htCompiled["Vectorized"]], True,
  TestID -> "hardening-smooth-model-is-vectorised"]
VerificationTest[
  Max[Table[Max[Abs[Flatten[N[htEvaluate[True][key]] - N[htEvaluate[False][key]]]]],
    {key, {"Mean", "ParameterGradient", "ParameterHessian"}}]] < 10.^-10, True,
  TestID -> "hardening-vectorised-evaluation-equals-per-observation"]
VerificationTest[
  htPrivate["nleCompileModel"][If[age > 500, asym, asym/2] + xmid + scal,
    {asym, xmid, scal}, htRules]["Vectorized"], None,
  TestID -> "hardening-non-listable-model-keeps-reference-path"]

(* ==== Cases added after independent review ==== *)
ClearAll[htA, htB, htT];
htGB = htPrivate["gaussianResidualBlocks"]; htGW = htPrivate["gaussianBlockWhiten"];
htDenseCovariance[blocks_Association] := Module[
  {r = ConstantArray[0., {blocks["ObservationCount"], blocks["ObservationCount"]}]},
  Do[r[[b["Rows"], b["Rows"]]] = Normal[b["CovarianceMatrix"]], {b, blocks["Blocks"]}]; r];

(* ---- interleaved rows and a non-diagonal factor ---- *)
htPerm = {3, 17, 8, 1, 25, 12, 30, 5, 21, 14, 9, 27, 2, 19, 11, 23, 6, 29, 16, 4, 26,
  13, 20, 7, 28, 10, 22, 15, 24, 18};
htGroupsShuffled = htGroups[[htPerm]]; htTimesShuffled = htData[[htPerm, 1]];
htAR = htGB[<|"Type" -> "AR1", "Phi" -> .5|>, htGroupsShuffled, htTimesShuffled, .7,
  htScales, htWeights];
htZShuffled = htPrivate["gaussianSparseRandomDesign"][ConstantArray[{1.}, htN],
  htGroupsShuffled]["DesignMatrix"];
htWhitened = htGW[htZShuffled, htAR];
VerificationTest[Sort[Join @@ Lookup[htAR["Blocks"], "Rows"]] === Range[htN] &&
    Join @@ Lookup[htAR["Blocks"], "Rows"] =!= Range[htN], True,
  TestID -> "hardening-review-blocks-are-interleaved"]
VerificationTest[
  Max[Abs[Flatten[Normal[htWhitened] - htGW[Normal[htZShuffled], htAR]]]] < 10.^-12, True,
  TestID -> "hardening-review-sparse-whitening-interleaved-ar1-equals-dense"]
VerificationTest[
  Max[Abs[Flatten[Normal[Transpose[htWhitened].htWhitened] -
    Transpose[Normal[htZShuffled]].Inverse[htDenseCovariance[htAR]].Normal[htZShuffled]]]] <
    10.^-10, True,
  TestID -> "hardening-review-whitening-reproduces-inverse-covariance-quadratic-form"]

(* ---- nonlinear residual solve: diagonal path against dense path ---- *)
htVector = N[Sin[Range[htN]]]; htMatrix = N[Table[Cos[i j], {i, htN}, {j, 3}]];
VerificationTest[
  Max[Abs[htPrivate["nleResidualSolve"][htVector, htDiagonal] -
      Inverse[htDenseCovariance[htDense]].htVector]] < 10.^-12 &&
    Max[Abs[Flatten[htPrivate["nleResidualSolve"][htMatrix, htDiagonal] -
      htPrivate["nleResidualSolve"][htMatrix, htDense]]]] < 10.^-12, True,
  TestID -> "hardening-review-residual-solve-diagonal-equals-dense"]

(* ---- the diagonal path rejects what the dense path rejected ---- *)
VerificationTest[
  htGB[None, {1, 1, 2, 2}, Automatic, 1.*^-200, {1., 1., 1., 1.},
    {1.*^300, 1.*^300, 1., 1.}], $Failed,
  TestID -> "hardening-review-diagonal-path-rejects-non-machine-covariance"]
VerificationTest[
  htGB[None, {1, 1, 2, 2}, Automatic, 1.*^-200, {1., 1., 1., 1.}, {1., 1., 1., 1.}], $Failed,
  TestID -> "hardening-review-diagonal-path-rejects-underflowing-variance"]

(* ---- group labels that contain other labels ---- *)
VerificationTest[
  Lookup[htGB[None, {{1, 2}, 1, 1., 4, {1, 2}, 1, 4, 1.}, Automatic, 1.,
    ConstantArray[1., 8], ConstantArray[1., 8]]["Blocks"], "Rows"],
  {{1, 5}, {2, 6}, {3, 8}, {4, 7}},
  TestID -> "hardening-review-list-valued-group-labels-partition-rows"]

(* ---- Kenward-Roger consumers of the block matrices ---- *)
htKRDiagonal = htFit[DegreesOfFreedomMethod -> "KenwardRoger"];
htKRDense = htFit[DegreesOfFreedomMethod -> "KenwardRoger",
  ResidualCorrelation -> <|"Type" -> "CompoundSymmetry", "Rho" -> 0.|>,
  ResidualGrouping -> subject];
htEntry[fit_, key_] := Lookup[fit["ParameterTableEntries"], key];
VerificationTest[
  htKRDiagonal["DegreesOfFreedomMethod"] === "KenwardRoger" &&
    htKRDense["DegreesOfFreedomMethod"] === "KenwardRoger" &&
    Max[Abs[htEntry[htKRDiagonal, "DegreesOfFreedom"] - htEntry[htKRDense, "DegreesOfFreedom"]]] < 10.^-4 &&
    Max[Abs[htEntry[htKRDiagonal, "StandardError"] - htEntry[htKRDense, "StandardError"]]] < 10.^-6, True,
  TestID -> "hardening-review-kenward-roger-diagonal-equals-dense"]

(* ---- vectorised nonlinear evaluation: exact data, broadcast, n = p ---- *)
htCompare[model_, parameters_List, rows_List, groupIndex_List, beta_List, u_List] := Module[
  {compiled, design, evaluate},
  compiled = htPrivate["nleCompileModel"][model, parameters, Thread[{htT} -> #] & /@ rows];
  design = htPrivate["nleRandomParameterDesign"][parameters,
    {<|"Parameters" -> {First[parameters]}, "GroupIndex" -> groupIndex,
      "GroupCount" -> Max[groupIndex]|>}, Length[rows]];
  evaluate[flag_] := Block[{MMAMixedEffects`Private`$nleUseVectorizedEvaluation = flag},
    htPrivate["nleEvaluateCompiled"][compiled, beta, u,
      design["ObservationParameterDesign"], Automatic, True]];
  {AssociationQ[compiled["Vectorized"]],
   Max[Table[Max[Abs[Flatten[N[evaluate[True][key]] - N[evaluate[False][key]]]]],
     {key, {"Mean", "ParameterGradient", "ParameterHessian"}}]],
   Dimensions[evaluate[True]["ParameterHessian"]]}];
VerificationTest[
  htCompare[htA + htB Floor[100 htT], {htA, htB},
    List /@ ({29, 57, 58, 7, 14, 28, 55, 56, 99}/100), {1, 1, 1, 2, 2, 2, 3, 3, 3},
    {4.8, 2.}, {.3, -.2, .5}],
  {True, 0., {9, 2, 2}},
  SameTest -> (First[#1] === First[#2] && #1[[2]] < 10.^-12 && Last[#1] === Last[#2] &),
  TestID -> "hardening-review-exact-covariates-in-discontinuous-model"]
VerificationTest[
  htCompare[htA + htB htT, {htA, htB}, List /@ {1., 2., 3., 4.}, {1, 1, 2, 2},
    {1., 2.}, {.1, -.1}],
  {True, 0., {4, 2, 2}},
  SameTest -> (First[#1] === First[#2] && #1[[2]] < 10.^-12 && Last[#1] === Last[#2] &),
  TestID -> "hardening-review-constant-derivatives-are-broadcast"]
VerificationTest[
  htCompare[htA Exp[-htB htT], {htA, htB}, List /@ {1., 2.}, {1, 2}, {3., .4}, {.2, -.1}],
  {True, 0., {2, 2, 2}},
  SameTest -> (First[#1] === First[#2] && #1[[2]] < 10.^-12 && Last[#1] === Last[#2] &),
  TestID -> "hardening-review-observation-count-equal-to-parameter-count"]

(* ---- option handling ---- *)
VerificationTest[
  Quiet[Check[htFit[WorkingPrecision -> Automatic]; htFit[WorkingPrecision -> $MachinePrecision];
    "silent", "message", MixedEffectsModelFit::wprec]], "silent",
  TestID -> "hardening-review-machine-precision-synonyms-are-silent"]

(* ---- explicit failures instead of silent or generic ones ---- *)
htBinary = Flatten[Table[{N[t], "g" <> ToString[g],
    Boole[FractionalPart[997. Abs[Sin[12.9898 (1000 g + 13 t)]]] <
      1/(1 + Exp[-(-1.2 + .5 t + 1.1 Sin[2.4 g])])]}, {g, 8}, {t, 0, 5}], 1];
htMessageTags[expression_] := Module[{tags = {}, result},
  Internal`HandlerBlock[{"Message", Function[held,
      tags = Join[tags, Cases[held, HoldPattern[MessageName[
        GeneralizedMixedEffectsModelFit | NonlinearMixedEffectsModelFit, tag_]] :> tag,
        Infinity]]]},
    result = Quiet[expression]];
  {result, DeleteDuplicates[tags]}];
SetAttributes[htMessageTags, HoldAll];
VerificationTest[
  htMessageTags[GeneralizedMixedEffectsModelFit[htBinary, {1, htT}, {{1}, htG}, {htT, htG},
    ExponentialFamily -> "Binomial", LikelihoodApproximation -> "AdaptiveGaussHermite",
    QuadratureOrder -> 15, MaxQuadraturePoints -> 10]],
  {$Failed, {"quadpts"}},
  TestID -> "hardening-generalized-quadrature-budget-fails-explicitly"]
VerificationTest[
  htMessageTags[NonlinearMixedEffectsModelFit[htData, htA + htB htT, {htA -> 1., htB -> 1.},
    {{htA}, htG}, {htT, htG}, LikelihoodApproximation -> "AdaptiveGaussHermite",
    QuadratureOrder -> 15, MaxQuadraturePoints -> 10]],
  {$Failed, {"quadpts"}},
  TestID -> "hardening-nonlinear-quadrature-budget-fails-explicitly"]
VerificationTest[
  htMessageTags[NonlinearMixedEffectsModelFit[htData, htA + htB htT, {htA -> 1., htB -> 1.},
    {{htA}, htG}, {htT, htG}, ResidualCorrelation -> {"AR1", Automatic},
    ResidualGrouping -> htG, ResidualCovariate -> htT]],
  {$Failed, {"resauto"}},
  TestID -> "hardening-nonlinear-automatic-residual-parameter-is-rejected"]
VerificationTest[
  htMessageTags[NonlinearMixedEffectsModelFit[htData, htA + htB htT, {htA -> 1., htB -> 1.},
    {{htA}, htG}, {htT, htG}, VarianceFunction -> <|"Type" -> "Power", "Power" -> Automatic|>,
    VarianceCovariate -> htT]],
  {$Failed, {"resauto"}},
  TestID -> "hardening-nonlinear-automatic-variance-parameter-is-rejected"]
VerificationTest[
  With[{fit = Quiet[GeneralizedMixedEffectsModelFit[htBinary, {1, htT}, {{1}, htG}, {htT, htG},
      ExponentialFamily -> "Binomial", LikelihoodApproximation -> "AdaptiveGaussHermite",
      QuadratureOrder -> 5]]}, Head[fit] === MixedEffectsModel && TrueQ[fit["Converged"]]],
  True, TestID -> "hardening-generalized-quadrature-within-budget-still-fits"]

(* ---- prediction options with positional arguments; boundary flag ---- *)
htPlain = htFit[];
VerificationTest[
  {htPlain[2., "s3", IncludeRandomEffects -> False] === htPlain[2., "unseen level"],
   htPlain[2., "s3", IncludeRandomEffects -> False] === htPlain[{2., "s3"}, IncludeRandomEffects -> False],
   htPlain[2., "s3"] =!= htPlain[2., "unseen level"],
   Quiet[htPlain[2., "unseen level", NewGroupAction -> "Fail"]]},
  {True, True, True, $Failed},
  TestID -> "hardening-positional-prediction-accepts-options"]
htBoundaryData = Flatten[Table[{N[k], "s" <> ToString[g],
    5. + 2. k + 3. Sin[1.9 g] + .5 InverseCDF[NormalDistribution[],
      .001 + .998 FractionalPart[997. Abs[Sin[12.9898 (40 g + k)]]]]}, {g, 10}, {k, 0, 5}], 1];
VerificationTest[
  With[{fit = MixedEffectsModelFit[htBoundaryData, {1, t}, {{1, t}, subject}, {t, subject},
      ProgressReporting -> False]},
    {fit["SingularFit"], Abs[fit["RandomEffectCorrelationMatrices"][[1, 1, 2]]] > 1 - 10.^-6}],
  {True, True},
  TestID -> "hardening-perfectly-correlated-random-effects-are-flagged-singular"]

(* ---- a resolved core family is accepted as ExponentialFamily ---- *)
htCounts = Flatten[Table[{N[Mod[k, 3]], "g" <> ToString[g],
    Floor[Exp[.3 + .35 Mod[k, 3] + .5 Sin[2.2 g]] +
      FractionalPart[997. Abs[Sin[3.7 g + 9.1 k]]]]}, {g, 8}, {k, 6}], 1];
VerificationTest[
  Table[With[{byName = GeneralizedMixedEffectsModelFit[htCounts, {1, htT}, {{1}, htG},
        {htT, htG}, ExponentialFamily -> family, ProgressReporting -> False],
      byAssociation = GeneralizedMixedEffectsModelFit[htCounts, {1, htT}, {{1}, htG},
        {htT, htG}, ExponentialFamily -> MixedEffectsFamily[family],
        ProgressReporting -> False]},
    Head[byAssociation] === MixedEffectsModel &&
      byName["LogLikelihood"] === byAssociation["LogLikelihood"]], {family, {"Poisson"}}],
  {True},
  TestID -> "hardening-resolved-core-family-association-is-accepted"]
VerificationTest[
  MixedEffectsFamily[MixedEffectsFamily["Binomial"], LinkFunction -> "Probit"]["Name"],
  "Probit", TestID -> "hardening-resolved-core-family-accepts-link-override"]

(* ---- no dense-vector . sparse-matrix products ----
   In Wolfram 15.0.1 the kernel routine behind Dot[denseVector, sparseMatrix]
   checks its result for overflow starting one element before the result
   buffer.  The read is invalid when the buffer begins a memory page, and the
   kernel then terminates.  The nonlinear engine performed about 600,000 such
   products in a small fit and did terminate the kernel in a sequence of two
   adaptive-quadrature fits.  The engines must not use this product at all. *)
htDenseTimesSparse[expression_] := Module[{count = 0, active = True, result},
  Internal`InheritedBlock[{Dot},
    Unprotect[Dot];
    Dot[first___, vector_?(VectorQ[#, NumericQ] && Head[#] =!= SparseArray &),
        matrix_SparseArray?MatrixQ, rest___] /; active :=
      Block[{active = False}, count++; Dot[first, vector, matrix, rest]];
    result = expression];
  {count, result}];
SetAttributes[htDenseTimesSparse, HoldAll];
VerificationTest[
  htDenseTimesSparse[{1., 2.} . SparseArray[{{1, 2} -> 3.}, {2, 4}]][[1]], 1,
  TestID -> "hardening-dense-times-sparse-detector-detects"]
VerificationTest[
  htDenseTimesSparse[Module[{fit = NonlinearMixedEffectsModelFit[htData, htA + htB htT,
        {htA -> 1., htB -> 1.}, {{htA, htB}, htG}, {htT, htG}, OptimizationStarts -> 1,
        ProgressReporting -> False]},
     {Head[fit], NumericQ[fit[2., "s3"]], Length[fit["MarginalPredictedResponse"]]}]],
  {0, {MixedEffectsModel, True, Length[htData]}},
  TestID -> "hardening-nonlinear-fit-has-no-dense-times-sparse-product"]
VerificationTest[
  htDenseTimesSparse[Head[NonlinearMixedEffectsModelFit[htData, htA Exp[htB htT/10],
     {htA -> 2., htB -> 1.}, {{htB}, htG}, {htT, htG}, OptimizationStarts -> 1,
     LikelihoodApproximation -> "AdaptiveGaussHermite", QuadratureOrder -> 3,
     ProgressReporting -> False]]],
  {0, MixedEffectsModel},
  TestID -> "hardening-nonlinear-quadrature-has-no-dense-times-sparse-product"]
VerificationTest[
  htDenseTimesSparse[{Head[htFit[DegreesOfFreedomMethod -> "KenwardRoger"]],
    Head[htFit[ResidualCorrelation -> {"AR1", Automatic}, ResidualGrouping -> subject,
      ResidualCovariate -> t]],
    Head[GeneralizedMixedEffectsModelFit[htBinary, {1, htT}, {{1}, htG}, {htT, htG},
      ExponentialFamily -> "Binomial", ProgressReporting -> False]]}],
  {0, {MixedEffectsModel, MixedEffectsModel, MixedEffectsModel}},
  TestID -> "hardening-linear-and-generalized-fits-have-no-dense-times-sparse-product"]
(* The stacked product reproduces the per-observation definition exactly. *)
VerificationTest[
  Module[{evaluated = htEvaluate[True], reference},
    reference = MapThread[#1 . Normal[#2] &,
      {evaluated["ParameterGradient"], htDesign["ObservationParameterDesign"]}];
    {Head[evaluated["RandomJacobian"]], Dimensions[evaluated["RandomJacobian"]],
     Max[Abs[Normal[evaluated["RandomJacobian"]] - reference]]}],
  {SparseArray, {15, 3}, 0.},
  SameTest -> (Most[#1] === Most[#2] && Last[#1] < 10.^-12 &),
  TestID -> "hardening-stacked-random-jacobian-equals-per-observation-products"]

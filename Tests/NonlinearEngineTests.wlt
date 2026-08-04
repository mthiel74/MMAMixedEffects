ancestors = DeleteDuplicates@FixedPointList[DirectoryName, ExpandFileName[Directory[]]];
roots = DeleteDuplicates@Flatten[
  ({#, FileNameJoin[{#, "work", "MMA MixedEffects"}],
      FileNameJoin[{#, "MMA MixedEffects"}]} &) /@ ancestors];
packageRoot = SelectFirst[roots,
  FileExistsQ[FileNameJoin[{#, "Kernel", "NonlinearEngine.wl"}]] &, $Failed];
If[packageRoot === $Failed,
  Print["NonlinearEngineTests: package root not found from ", Directory[]]; Abort[]];
Get[FileNameJoin[{packageRoot, "Kernel", "GaussianEngine.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "GeneralizedEngine.wl"}]];
Get[FileNameJoin[{packageRoot, "Kernel", "NonlinearEngine.wl"}]];

compile = MMAMixedEffects`Private`nleCompileModel;
randomDesign = MMAMixedEffects`Private`nleRandomParameterDesign;
residualBlocks = MMAMixedEffects`Private`nleResidualBlocks;
evaluate = MMAMixedEffects`Private`nleEvaluateCompiled;
components = MMAMixedEffects`Private`nleConditionalComponents;
modeFunction = MMAMixedEffects`Private`nleConditionalMode;
laplace = MMAMixedEffects`Private`nleLaplaceMarginalNLL;
aghq = MMAMixedEffects`Private`nleAdaptiveGaussHermiteMarginalNLL;
fixedCovariance = MMAMixedEffects`Private`nleFixedCovariance;

logisticExpression = asym/(1. + Exp[(xmid - age)/scal]);
ages = N[{100, 250, 500, 750, 1000}];
compiled = compile[logisticExpression, {asym, xmid, scal},
  (Thread[{age} -> {#}] &) /@ ages];

VerificationTest[
  compiled["ObservationCount"], 5,
  TestID -> "nonlinear-symbolic-compile-observation-count"]

VerificationTest[
  compile[asym/(1. + Exp[(xmld - age)/scal]), {asym, xmid, scal},
    (Thread[{age} -> {#}] &) /@ ages]["UnresolvedSymbols"],
  {xmld}, TestID -> "nonlinear-symbolic-compile-reports-exact-unresolved-symbol"]

VerificationTest[
  Abs[N[compiled["GradientExpressions"][[1, 1]] /.
      {xmid -> 725., scal -> 350.}] -
    1/(1 + Exp[(725. - ages[[1]])/350.])] < 10^-12,
  True, TestID -> "nonlinear-symbolic-first-derivative"]

VerificationTest[
  Simplify[compiled["HessianExpressions"][[1, 1, 1]]],
  0, TestID -> "nonlinear-symbolic-second-derivative"]

designInfo = randomDesign[{asym, xmid, scal}, {
  <|"Parameters" -> {asym}, "GroupIndex" -> {1, 1, 1, 2, 2},
    "GroupCount" -> 2, "Lambda" -> {{18.}}|>,
  <|"Parameters" -> {xmid}, "GroupIndex" -> {1, 1, 2, 2, 2},
    "GroupCount" -> 2, "Lambda" -> {{25.}}|>
  }, 5];

VerificationTest[
  {designInfo["SphericalRandomEffectCount"],
    Head[First[designInfo["ObservationParameterDesign"]]]},
  {4, SparseArray}, TestID -> "nonlinear-multiple-grouping-sparse-design"]

VerificationTest[
  Dimensions /@ designInfo["ObservationParameterDesign"],
  ConstantArray[{3, 4}, 5], TestID -> "nonlinear-multiple-grouping-dimensions"]

evaluatedMultiple = evaluate[compiled, {200., 700., 300.}, {.2, -.1, .3, -.2},
  designInfo["ObservationParameterDesign"]];
VerificationTest[
  evaluatedMultiple["ParameterValues"][[1]], {203.6, 707.5, 300.},
  SameTest -> (Max[Abs[#1 - #2]] < 10^-11 &),
  TestID -> "nonlinear-multiple-grouping-parameter-map"]

(* Orange-like random-asymptote data. *)
orangeTree = Flatten[Table[ConstantArray[tree, 5], {tree, 3}]];
orangeAge = Flatten[Table[ages, {3}]];
orangeCompiled = compile[logisticExpression, {asym, xmid, scal},
  (Thread[{age} -> {#}] &) /@ orangeAge];
orangeDesignInfo = randomDesign[{asym, xmid, scal}, {
  <|"Parameters" -> {asym}, "GroupIndex" -> orangeTree,
    "GroupCount" -> 3, "Lambda" -> {{15.}}|>
  }, Length[orangeAge]];
orangeDesign = orangeDesignInfo["ObservationParameterDesign"];
orangeTruth = evaluate[orangeCompiled, {200., 725., 350.}, {-.7, .1, .6}, orangeDesign];
orangeY = orangeTruth["Mean"] +
  Flatten[Table[{-.8, .3, .5, -.2, .1}, {3}]];
orangeBlocks = residualBlocks[None, orangeTree, orangeAge, 2., "Identity",
  orangeAge, Automatic, ConstantArray[1., Length[orangeAge]]];

VerificationTest[
  AssociationQ[orangeBlocks] && orangeBlocks["ObservationCount"] == 15,
  True, TestID -> "nonlinear-orange-residual-blocks"]

orangeAtZero = components[orangeCompiled, {200., 725., 350.}, {0., 0., 0.},
  orangeY, orangeDesign, orangeBlocks];

VerificationTest[
  With[{h = 10^-5, f = Function[u, components[orangeCompiled,
      {200., 725., 350.}, u, orangeY, orangeDesign, orangeBlocks]["Objective"]]},
    Max[Abs[orangeAtZero["Gradient"] - Table[
      (f[h UnitVector[3, j]] - f[-h UnitVector[3, j]])/(2 h), {j, 3}]]] < 10^-6],
  True, TestID -> "nonlinear-exact-conditional-gradient"]

VerificationTest[
  With[{h = 2.*^-4, f = Function[u, components[orangeCompiled,
      {200., 725., 350.}, u, orangeY, orangeDesign, orangeBlocks]["Objective"]]},
    Max[Abs[Normal[orangeAtZero["Hessian"]] -
      Table[If[j == k,
        (f[h UnitVector[3, j]] - 2 f[ConstantArray[0., 3]] +
          f[-h UnitVector[3, j]])/h^2,
        (f[h UnitVector[3, j] + h UnitVector[3, k]] -
          f[h UnitVector[3, j] - h UnitVector[3, k]] -
          f[-h UnitVector[3, j] + h UnitVector[3, k]] +
          f[-h UnitVector[3, j] - h UnitVector[3, k]])/(4 h^2)],
        {j, 3}, {k, 3}]]] < 3.*^-4],
  True, TestID -> "nonlinear-exact-conditional-hessian"]

VerificationTest[
  Module[{curvedDesign, curvedMean, curvedResponse, curvedBlocks, curvedFit},
    curvedDesign = randomDesign[{asym, xmid, scal}, {
      <|"Parameters" -> {xmid}, "GroupIndex" -> ConstantArray[1, 5],
        "GroupCount" -> 1, "Lambda" -> {{20.}}|>}, 5][
        "ObservationParameterDesign"];
    curvedMean = evaluate[compiled, {200., 725., 350.}, {0.}, curvedDesign]["Mean"];
    curvedResponse = curvedMean + {1.2, -.4, .7, -.9, .3};
    curvedBlocks = residualBlocks[None, ConstantArray[1, 5], ages, 2.,
      "Identity", ages];
    curvedFit = components[compiled, {200., 725., 350.}, {0.},
      curvedResponse, curvedDesign, curvedBlocks];
    Norm[Normal[curvedFit["SecondDerivativeCorrection"]], "Frobenius"] > 10^-6],
  True, TestID -> "nonlinear-hessian-is-not-gauss-newton"]

orangeMode = modeFunction[orangeCompiled, {200., 725., 350.}, {0., 0., 0.},
  orangeY, orangeDesign, orangeBlocks];
VerificationTest[
  orangeMode["Converged"] && orangeMode["GradientNorm"] < 10^-7 &&
    MemberQ[{"Requested", "Relaxed"}, orangeMode["ConvergenceLevel"]],
  True, TestID -> "nonlinear-damped-conditional-mode"]

VerificationTest[
  NumericQ[laplace[orangeCompiled, {200., 725., 350.}, {0., 0., 0.},
    orangeY, orangeDesign, orangeBlocks]],
  True, TestID -> "nonlinear-orange-laplace-finite"]

VerificationTest[
  With[{f = Function[u, components[orangeCompiled, {200., 725., 350.}, u,
      orangeY, orangeDesign, orangeBlocks]["Objective"]]},
    f[{0., 0., 0.}] == f[{0., 0., 0.}] &&
      f[{.2, -.1, .3}] == f[{.2, -.1, .3}] &&
      f[{0., 0., 0.}] == orangeAtZero["Objective"]],
  True, TestID -> "nonlinear-objective-repeatability-no-state"]

(* Scalar random effect: adaptive quadrature has a direct NIntegrate oracle. *)
scalarAges = N[{100, 300, 600, 900}];
scalarCompiled = compile[logisticExpression, {asym, xmid, scal},
  (Thread[{age} -> {#}] &) /@ scalarAges];
scalarDesignInfo = randomDesign[{asym, xmid, scal}, {
  <|"Parameters" -> {asym}, "GroupIndex" -> ConstantArray[1, 4],
    "GroupCount" -> 1, "Lambda" -> {{12.}}|>
  }, 4];
scalarDesign = scalarDesignInfo["ObservationParameterDesign"];
scalarBlocks = residualBlocks[None, ConstantArray[1, 4], scalarAges, 3.,
  "Identity", scalarAges];
scalarY = {47.2, 74.8, 115.5, 151.1};
scalarBeta = {205., 720., 340.};

VerificationTest[
  Abs[aghq[scalarCompiled, scalarBeta, {0.}, scalarY, scalarDesign, scalarBlocks,
      Automatic, "QuadratureOrder" -> 1] -
    laplace[scalarCompiled, scalarBeta, {0.}, scalarY, scalarDesign, scalarBlocks]] < 10^-10,
  True, TestID -> "nonlinear-one-point-aghq-equals-laplace"]

scalarJoint = Function[u, components[scalarCompiled, scalarBeta, u, scalarY,
  scalarDesign, scalarBlocks]["Objective"]];
scalarOracle = MMAMixedEffects`Private`nleScalarNIntegrateMarginalNLL[scalarJoint];
VerificationTest[
  Abs[aghq[scalarCompiled, scalarBeta, {0.}, scalarY, scalarDesign, scalarBlocks,
      Automatic, "QuadratureOrder" -> 17] - scalarOracle] < 2.*^-7,
  True, TestID -> "nonlinear-scalar-aghq-versus-nintegrate"]

VerificationTest[
  MMAMixedEffects`Private`nleRandomEffectComponents[orangeDesign, orangeBlocks],
  {{1}, {2}, {3}}, TestID -> "nonlinear-quadrature-component-factorization"]

VerificationTest[
  Abs[aghq[orangeCompiled, {200., 725., 350.}, {0., 0., 0.}, orangeY,
      orangeDesign, orangeBlocks, Automatic, "QuadratureOrder" -> 5,
      "ComponentFactorization" -> True] -
    aghq[orangeCompiled, {200., 725., 350.}, {0., 0., 0.}, orangeY,
      orangeDesign, orangeBlocks, Automatic, "QuadratureOrder" -> 5,
      "ComponentFactorization" -> False]] < 10^-9,
  True, TestID -> "nonlinear-factorized-versus-full-aghq"]

(* Loblolly-like exponential growth, heteroscedastic and continuously
   correlated within seed; a crossed site factor perturbs the rate. *)
lobAge = N[Flatten[Table[{3, 5, 8, 12}, {4}]]];
seed = Flatten[Table[ConstantArray[s, 4], {s, 4}]];
site = Flatten[Table[ConstantArray[If[s <= 2, 1, 2], 4], {s, 4}]];
lobExpression = initial + amplitude (1. - Exp[-rate age]);
lobCompiled = compile[lobExpression, {initial, amplitude, rate},
  (Thread[{age} -> {#}] &) /@ lobAge];
lobDesignInfo = randomDesign[{initial, amplitude, rate}, {
  <|"Parameters" -> {amplitude}, "GroupIndex" -> seed, "GroupCount" -> 4,
    "Lambda" -> {{1.8}}|>,
  <|"Parameters" -> {rate}, "GroupIndex" -> site, "GroupCount" -> 2,
    "Lambda" -> {{.012}}|>
  }, Length[lobAge]];
lobDesign = lobDesignInfo["ObservationParameterDesign"];
lobBlocks = residualBlocks[<|"Type" -> "ContinuousAR1", "Phi" -> .7|>, seed,
  lobAge, .7, <|"Type" -> "Power", "Power" -> .15|>, lobAge,
  Automatic, Table[1. + Mod[i, 3]/4., {i, Length[lobAge]}]];
lobTruth = evaluate[lobCompiled, {1.5, 28., .18},
  {-.4, .2, .5, -.3, .25, -.2}, lobDesign];
lobY = lobTruth["Mean"] + .15 Sin[Range[Length[lobAge]]];

VerificationTest[
  {lobDesignInfo["SphericalRandomEffectCount"], Length[lobBlocks["Blocks"]]},
  {6, 4}, TestID -> "nonlinear-loblolly-crossed-correlated-structure"]

VerificationTest[
  NumericQ[laplace[lobCompiled, {1.5, 28., .18}, ConstantArray[0., 6],
    lobY, lobDesign, lobBlocks, .25]],
  True, TestID -> "nonlinear-loblolly-offset-weight-correlation-laplace"]

VerificationTest[
  FailureQ[aghq[lobCompiled, {1.5, 28., .18}, ConstantArray[0., 6], lobY,
    lobDesign, lobBlocks, Automatic, "QuadratureOrder" -> 7,
    "MaxQuadraturePoints" -> 1000, "ComponentFactorization" -> False]],
  True, TestID -> "nonlinear-multidimensional-grid-limit-explicit"]

VerificationTest[
  With[{result = fixedCovariance[Function[b,
      .5 ((b - {2., -1.}).{{4., 1.}, {1., 3.}}.(b - {2., -1.}))],
      {2., -1.}, 10^-4]},
    Max[Abs[result["FixedEffectCovariance"] - Inverse[{{4., 1.}, {1., 3.}}]]] < 10^-7],
  True, TestID -> "nonlinear-fixed-covariance-marginal-hessian"]

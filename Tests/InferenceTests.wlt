testRoot = SelectFirst[
  NestList[DirectoryName, Directory[], 8],
  FileExistsQ[FileNameJoin[{#, "Kernel", "Inference.wl"}]] &,
  Missing["InferenceModuleNotFound"]];
If[MissingQ[testRoot],
  Print["InferenceTests: cannot locate Kernel/Inference.wl from ", Directory[]];
  Abort[]];
inferenceFile = FileNameJoin[{testRoot, "Kernel", "Inference.wl"}];
Get[inferenceFile];

sat = MMAMixedEffects`Private`satterthwaiteInference;
kr = MMAMixedEffects`Private`kenwardRogerInference;
kr1 = MMAMixedEffects`Private`kenwardRoger1DInference;
cdj = MMAMixedEffects`Private`centralDifferenceJacobian;
cdh = MMAMixedEffects`Private`centralDifferenceHessian;
dcheck = MMAMixedEffects`Private`centralDifferenceDerivativeCheck;

(* A compact, positive-definite two-parameter covariance example. *)
beta = {1.2, -0.4};
phi = {{0.09, 0.01}, {0.01, 0.04}};
jacPhi = {{{0.03, 0.005}, {0.005, 0.01}},
          {{0.01, -0.002}, {-0.002, 0.02}}};
varParCov = {{0.25, 0.03}, {0.03, 0.16}};

one = sat[beta, phi, varParCov, jacPhi, {0., 1.}];
expectedVar = phi[[2, 2]];
expectedGrad = {jacPhi[[1, 2, 2]], jacPhi[[2, 2, 2]]};
expectedDF = 2 expectedVar^2/(expectedGrad.varParCov.expectedGrad);

VerificationTest[Abs[one["Estimate"] + 0.4] < 10^-12, True,
  TestID -> "satterthwaite-1d-estimate"]
VerificationTest[Abs[one["StandardError"] - 0.2] < 10^-12, True,
  TestID -> "satterthwaite-1d-standard-error"]
VerificationTest[Abs[one["DenominatorDegreesOfFreedom"] - expectedDF] < 10^-10,
  True, TestID -> "satterthwaite-1d-df-identity"]
VerificationTest[Abs[one["DenominatorDegreesOfFreedom"] - 31.683168316831686] < 10^-10,
  True, TestID -> "satterthwaite-1d-fixed-reference-value"]
VerificationTest[one["StatisticType"], "t", TestID -> "satterthwaite-1d-t"]
VerificationTest[0. <= one["PValue"] <= 1., True,
  TestID -> "satterthwaite-1d-p-range"]
VerificationTest[Length[one["ConfidenceInterval"]], 2,
  TestID -> "satterthwaite-1d-confidence-interval"]

multi = sat[beta, phi, varParCov, jacPhi, IdentityMatrix[2]];
waldF = beta.Inverse[phi].beta/2.;
VerificationTest[Abs[multi["Statistic"] - waldF] < 10^-9, True,
  TestID -> "satterthwaite-multidf-wald-identity"]
VerificationTest[multi["NumeratorDegreesOfFreedom"], 2,
  TestID -> "satterthwaite-multidf-rank"]
VerificationTest[Length[multi["ComponentDegreesOfFreedom"]], 2,
  TestID -> "satterthwaite-multidf-component-df"]
VerificationTest[Dimensions[multi["ConfidenceInterval"]], {2, 2},
  TestID -> "satterthwaite-multidf-marginal-ci"]

rankDeficient = sat[beta, phi, varParCov, jacPhi, {{1., 0.}, {2., 0.}}];
VerificationTest[rankDeficient["NumeratorDegreesOfFreedom"], 1,
  TestID -> "satterthwaite-rank-deficient-contrast"]

VerificationTest[
 MMAMixedEffects`Private`satterthwaiteFDenominatorDF[{12., 12. + 10^-10}],
 12.00000000005, SameTest -> (Abs[#1 - #2] < 10^-9 &),
 TestID -> "satterthwaite-equal-component-df-mean"]
VerificationTest[
 MMAMixedEffects`Private`satterthwaiteFDenominatorDF[{1.8, 30.}], 2.,
 TestID -> "satterthwaite-low-component-df-floor"]

(* Derivative identity for Phi(theta)=(X' V(theta)^-1 X)^-1. *)
x = Table[{1., N[i]}, {i, 0, 7}];
g1 = IdentityMatrix[8];
g2 = Table[Boole[Quotient[i - 1, 2] == Quotient[j - 1, 2]], {i, 8}, {j, 8}];
theta0 = {1.4, 0.2};
vfun[t_] := t[[1]] g1 + t[[2]] g2;
phifun[t_] := Inverse[Transpose[x].Inverse[vfun[t]].x];
phi0 = phifun[theta0];
analyticJac = MMAMixedEffects`Private`fixedEffectCovarianceDerivatives[
  phi0, vfun[theta0], {g1, g2}, x];
numericJac = cdj[phifun, theta0, 10^-5];
jacCheck = dcheck[analyticJac, numericJac, 10^-7, 10^-6];
VerificationTest[jacCheck["Passed"], True,
  TestID -> "central-difference-validates-phi-derivatives"]
satFromV = MMAMixedEffects`Private`satterthwaiteInferenceFromV[
  beta, phi0, vfun[theta0], {g1, g2}, x, varParCov, {0., 1.}];
satFromJac = sat[beta, phi0, varParCov, analyticJac, {0., 1.}];
VerificationTest[Abs[satFromV["DenominatorDegreesOfFreedom"] -
   satFromJac["DenominatorDegreesOfFreedom"]] < 10^-10, True,
 TestID -> "satterthwaite-v-derivative-route-equivalence"]

quadratic[z_] := z[[1]]^2 + 3 z[[1]] z[[2]] + 4 z[[2]]^2;
VerificationTest[Max[Abs[Flatten[cdh[quadratic, {0.3, -0.7}, 10^-4] -
   {{2., 3.}, {3., 8.}}]]] < 10^-6, True,
 TestID -> "central-difference-hessian-quadratic"]

(* KR invariants on a small known marginal-covariance problem. *)
v0 = vfun[theta0];
info = MMAMixedEffects`Private`remlExpectedInformation[phi0, v0, {g1, g2}, x];
krAdj = MMAMixedEffects`Private`kenwardRogerCovarianceAdjustment[
  phi0, v0, {g1, g2}, x, <|"Information" -> info|>];
VerificationTest[SymmetricMatrixQ[krAdj["AdjustedCovariance"], Tolerance -> 10^-10],
  True, TestID -> "kr-adjusted-covariance-symmetric"]
VerificationTest[Min[Eigenvalues[krAdj["AdjustedCovariance"]]] > 0., True,
  TestID -> "kr-adjusted-covariance-positive"]
VerificationTest[Dimensions[krAdj["InformationMatrix"]], {2, 2},
  TestID -> "kr-information-dimensions"]

krFit = kr[{0.7, -0.25}, phi0, v0, {g1, g2}, x, IdentityMatrix[2],
  <|"Information" -> info|>];
VerificationTest[krFit["Method"], "KenwardRoger", TestID -> "kr-method-label"]
VerificationTest[krFit["NumeratorDegreesOfFreedom"], 2,
  TestID -> "kr-multidf-rank"]
VerificationTest[NumericQ[krFit["FScaling"]] && krFit["FScaling"] > 0., True,
  TestID -> "kr-positive-f-scaling"]
VerificationTest[0. <= krFit["PValue"] <= 1., True,
  TestID -> "kr-p-value-range"]
VerificationTest[Dimensions[krFit["ConfidenceInterval"]], {2, 2},
  TestID -> "kr-multidf-confidence-interval"]

krOne = kr1[{0.7, -0.25}, phi0, v0, {g1, g2}, x, {0., 1.},
  <|"Information" -> info|>];
VerificationTest[krOne["StatisticType"], "t", TestID -> "kr-1d-t-presentation"]
VerificationTest[krOne["FScaling"], 1., TestID -> "kr-1d-no-f-scaling"]
VerificationTest[Abs[krOne["Statistic"]^2 -
   ((krOne["Estimate"]^2)/(krOne["StandardError"]^2))] < 10^-10, True,
  TestID -> "kr-1d-t-square-identity"]

(* Zero variance-parameter uncertainty reduces both methods to Wald inference. *)
satWald = sat[beta, phi, ConstantArray[0., {2, 2}], jacPhi, {1., 0.}];
VerificationTest[satWald["DenominatorDegreesOfFreedom"], Infinity,
  TestID -> "zero-varpar-uncertainty-infinite-df"]
VerificationTest[Abs[satWald["Statistic"] - beta[[1]]/Sqrt[phi[[1, 1]]]] < 10^-12,
  True, TestID -> "zero-varpar-uncertainty-wald-statistic"]

VerificationTest[
 dcheck[{{1., 2.}}, {{1., 2. + 10^-8}}, 10^-7, 10^-7]["Passed"], True,
 TestID -> "derivative-check-helper-pass"]
VerificationTest[
 dcheck[{{1., 2.}}, {{1., 3.}}, 10^-7, 10^-7]["Passed"], False,
 TestID -> "derivative-check-helper-fail"]

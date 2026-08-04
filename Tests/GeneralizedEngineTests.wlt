searchAncestors = DeleteDuplicates[NestList[DirectoryName, Directory[], 10]];
packageCandidates = DeleteDuplicates[Flatten[
   ({#, FileNameJoin[{#, "work", "MMA MixedEffects"}]} &) /@ searchAncestors]];
packageRoot = SelectFirst[packageCandidates,
   FileExistsQ[FileNameJoin[{#, "Kernel", "GeneralizedEngine.wl"}]] &,
   Missing["PackageRootNotFound"]];
If[MissingQ[packageRoot],
  Print["GeneralizedEngineTests: package root not found from ", Directory[]]; Abort[]];
engineFile = FileNameJoin[{packageRoot, "Kernel", "GeneralizedEngine.wl"}];
Get[engineFile];

family[name_, link_: Automatic] := MMAMixedEffects`Private`geResolveFamily[name, link];

VerificationTest[
  MMAMixedEffects`Private`geFamilyNames[],
  {"Gaussian", "Binomial", "Poisson", "Gamma", "InverseGaussian"},
  TestID -> "family-registry"
]

VerificationTest[
  #["Name"] & /@ (family /@ {"Gaussian", "Binomial", "Poisson", "Gamma",
      "InverseGaussian"}),
  {"Identity", "Logit", "Log", "Inverse", "InverseSquare"},
  TestID -> "default-links"
]

VerificationTest[
  (Quiet[Remove["MMAMixedEffects`Private`afSetPrimaryDispersion"]];
   FailureQ[MMAMixedEffects`Private`geFamilyParameters[
     <|"Family" -> "NegativeBinomial2", "DispersionRole" ->
       "NegativeBinomialSize", "Parameters" -> <|"Size" -> 2.|>|>, 3.]]),
  True, TestID -> "advanced-family-missing-engine-fails-explicitly"]

VerificationTest[
  With[{f = family["Binomial"]},
    Max[Abs[(f["InverseLinkDerivative"] /@ {-2., 0., 2.}) -
       ({.1049935854035065, .25, .1049935854035065})]] < 10^-12],
  True, TestID -> "logit-inverse-derivative"
]

VerificationTest[
  And[
    MMAMixedEffects`Private`geValidateResponse["Poisson", {0, 1, 7}],
    !MMAMixedEffects`Private`geValidateResponse["Poisson", {0, 1.2}],
    MMAMixedEffects`Private`geValidateResponse["Binomial", {0, 2}, {2, 2}],
    !MMAMixedEffects`Private`geValidateResponse["Gamma", {1., 0.}]],
  True, TestID -> "response-validation"
]

VerificationTest[
  Abs[MMAMixedEffects`Private`geLogDensity["Poisson", 3., 2.] -
      Log[PDF[PoissonDistribution[2.], 3]]] < 10^-12,
  True, TestID -> "poisson-exact-log-density"
]

VerificationTest[
  Abs[MMAMixedEffects`Private`geLogDensity["Binomial", 3., .4, 1., 1., 8] -
      Log[PDF[BinomialDistribution[8, .4], 3]]] < 10^-12,
  True, TestID -> "binomial-exact-log-density"
]

VerificationTest[
  Abs[MMAMixedEffects`Private`geLogDensity["Gaussian", 1.3, .8, .7] -
      Log[PDF[NormalDistribution[.8, Sqrt[.7]], 1.3]]] < 10^-12,
  True, TestID -> "gaussian-exact-log-density"
]

VerificationTest[
  Abs[MMAMixedEffects`Private`geLogDensity["Gamma", 1.3, .8, .4] -
      Log[PDF[GammaDistribution[1/.4, .4 .8], 1.3]]] < 10^-12,
  True, TestID -> "gamma-exact-log-density"
]

VerificationTest[
  Abs[MMAMixedEffects`Private`geLogDensity["InverseGaussian", 1.3, .8, .4] -
      (-.5 (Log[2 Pi .4 1.3^3] + (1.3 - .8)^2/(.4 1.3 .8^2)))] < 10^-12,
  True, TestID -> "inverse-gaussian-exact-log-density"
]

VerificationTest[
  With[{p = MMAMixedEffects`Private`gePIRLSWorkingData[{0.}, {1.}, "Binomial"]},
    Abs[p["WorkingResponse"][[1]] - 2.] < 10^-12 &&
      Abs[p["WorkingWeights"][[1]] - .25] < 10^-12],
  True, TestID -> "binomial-pirls"
]

VerificationTest[
  With[{p = MMAMixedEffects`Private`gePIRLSWorkingData[Log[{2., 3.}], {1., 5.},
      "Poisson", Weights -> {2., .5}]},
    Max[Abs[p["WorkingWeights"] - {4., 1.5}]] < 10^-12],
  True, TestID -> "poisson-pirls-prior-weights"
]

VerificationTest[
  MMAMixedEffects`Private`geOffsetValues[Function[row, row[[1]] + 1.], 2,
    {{2.}, {5.}}],
  {3., 6.}, TestID -> "linear-offset-function"
]

x = SparseArray[{{1., 0.}, {1., 1.}, {1., 2.}}];
z = SparseArray[ConstantArray[{1.}, 3]];
lambda = SparseArray[{{.7}}];
beta = {Log[2.], .1};
y = {1., 3., 4.};
u0 = {.2};

VerificationTest[
  Head[MMAMixedEffects`Private`geConditionalComponents[beta, u0, y, x, z,
    lambda, "Poisson"]["RandomDesign"]],
  SparseArray, TestID -> "conditional-design-remains-sparse"
]

VerificationTest[
  With[{c = MMAMixedEffects`Private`geConditionalComponents[beta, u0, y, x, z,
      lambda, "Poisson"], h = 10^-5, f = MMAMixedEffects`Private`geConditionalComponents},
    Abs[c["Gradient"][[1]] -
      (f[beta, u0 + {h}, y, x, z, lambda, "Poisson"]["Objective"] -
       f[beta, u0 - {h}, y, x, z, lambda, "Poisson"]["Objective"])/(2 h)] < 10^-7],
  True, TestID -> "conditional-exact-gradient"
]

VerificationTest[
  With[{c = MMAMixedEffects`Private`geConditionalComponents[beta, u0, y, x, z,
      lambda, "Poisson"], h = 10^-4, f = MMAMixedEffects`Private`geConditionalComponents},
    Abs[Normal[c["Hessian"]][[1, 1]] -
      (f[beta, u0 + {h}, y, x, z, lambda, "Poisson"]["Objective"] -
       2 f[beta, u0, y, x, z, lambda, "Poisson"]["Objective"] +
       f[beta, u0 - {h}, y, x, z, lambda, "Poisson"]["Objective"])/h^2] < 10^-5],
  True, TestID -> "conditional-exact-hessian"
]

mode = MMAMixedEffects`Private`geConditionalMode[beta, {0.}, y, x, z, lambda,
  "Poisson"];

VerificationTest[
  mode["Converged"] && Norm[mode["Gradient"]] < 10^-8 &&
    MemberQ[{"Requested", "Relaxed"}, mode["ConvergenceLevel"]] &&
    NumericQ[mode["GradientNorm"]],
  True, TestID -> "conditional-mode"
]

VerificationTest[
  NumericQ[MMAMixedEffects`Private`geLaplaceMarginalNLL[beta, mode["Mode"], y,
    x, z, lambda, "Poisson"]],
  True, TestID -> "laplace-objective"
]

aghq = MMAMixedEffects`Private`geAdaptiveGaussHermiteMarginalNLL[beta,
  mode["Mode"], y, x, z, lambda, "Poisson", "QuadratureOrder" -> 15];

exactIntegral = NIntegrate[
  Exp[Total[MapThread[#1 Log[#2] - #2 - LogGamma[#1 + 1.] &,
      {y, Exp[x.beta + Flatten[z.lambda.{u}]]}]] - u^2/2]/Sqrt[2 Pi],
  {u, -Infinity, Infinity}, Method -> "GlobalAdaptive", AccuracyGoal -> 10,
  PrecisionGoal -> 10];

VerificationTest[
  Abs[aghq + Log[exactIntegral]] < 10^-8,
  True, TestID -> "scalar-aghq-versus-nintegrate"
]

VerificationTest[
  Abs[MMAMixedEffects`Private`geAdaptiveGaussHermiteMarginalNLL[beta,
      mode["Mode"], y, x, z, lambda, "Poisson", "QuadratureOrder" -> 1] -
    MMAMixedEffects`Private`geLaplaceMarginalNLL[beta, mode["Mode"], y, x, z,
      lambda, "Poisson"]] < 10^-10,
  True, TestID -> "one-point-aghq-equals-laplace"
]

z2 = SparseArray[{{1., 0.}, {1., 0.}, {0., 1.}, {0., 1.}}];
x2 = SparseArray[ConstantArray[{1.}, 4]];
y2 = {0., 1., 3., 2.};
lambda2 = SparseArray[DiagonalMatrix[{.5, .8}]];
mode2 = MMAMixedEffects`Private`geConditionalMode[{Log[1.5]}, {0., 0.}, y2,
  x2, z2, lambda2, "Poisson"];

VerificationTest[
  MMAMixedEffects`Private`geRandomEffectComponents[mode2["RandomDesign"]][
    "RandomEffectIndices"],
  {{1}, {2}}, TestID -> "quadrature-component-factorization"
]

VerificationTest[
  Abs[MMAMixedEffects`Private`geAdaptiveGaussHermiteMarginalNLL[{Log[1.5]},
      mode2["Mode"], y2, x2, z2, lambda2, "Poisson", "QuadratureOrder" -> 9,
      "ComponentFactorization" -> True] -
    MMAMixedEffects`Private`geAdaptiveGaussHermiteMarginalNLL[{Log[1.5]},
      mode2["Mode"], y2, x2, z2, lambda2, "Poisson", "QuadratureOrder" -> 9,
      "ComponentFactorization" -> False]] < 10^-10,
  True, TestID -> "factorized-versus-full-tensor-aghq"
]

VerificationTest[
  FailureQ[MMAMixedEffects`Private`geAdaptiveGaussHermiteMarginalNLL[{Log[1.5]},
    mode2["Mode"], y2, x2, z2, lambda2, "Poisson", "QuadratureOrder" -> 9,
    "ComponentFactorization" -> False, "MaxQuadraturePoints" -> 50]],
  True, TestID -> "multidimensional-grid-limit-is-explicit"
]

VerificationTest[
  With[{custom = family["Poisson", <|"Name" -> "Softplus",
      "InverseLinkFunction" -> Function[x, Log[1. + Exp[x]]]|>]},
    Abs[custom["InverseLinkDerivative"][.3] - 1./(1. + Exp[-.3])] < 10^-7],
  True, TestID -> "custom-link-numerical-derivative"
]

VerificationTest[
  With[{mu = {1., 2., 4.}, eta = Log[{1., 2., 4.}], yy = {0., 3., 5.}},
    And @@ (VectorQ[MMAMixedEffects`Private`geResiduals[yy, mu, eta, "Poisson", #],
      NumericQ] & /@ {"Response", "Pearson", "Working", "Deviance"})],
  True, TestID -> "all-residual-types"
]

VerificationTest[
  MMAMixedEffects`Private`gePredictResponse[{0., Log[2.]},
    SparseArray[{{1., 0.}, {1., 1.}}], "Poisson"],
  {1., 2.}, SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &),
  TestID -> "prediction-helper"
]

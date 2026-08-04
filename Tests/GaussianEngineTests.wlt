geAncestors = DeleteDuplicates@FixedPointList[DirectoryName, ExpandFileName[Directory[]]];
geRootCandidates = DeleteDuplicates@Flatten[
  ({#, FileNameJoin[{#, "work", "MMA MixedEffects"}],
      FileNameJoin[{#, "MMA MixedEffects"}]} &) /@ geAncestors];
gePackageRoot = SelectFirst[geRootCandidates,
  FileExistsQ[FileNameJoin[{#, "Kernel", "GaussianEngine.wl"}]] &,
  $Failed];
If[gePackageRoot === $Failed,
  Print["GaussianEngineTests: package root could not be found from ", Directory[]];
  Abort[]];
engineFile = FileNameJoin[{gePackageRoot, "Kernel", "GaussianEngine.wl"}];
Get[engineFile];

ge = MMAMixedEffects`Private`gaussianPreprocessData;
gs = MMAMixedEffects`Private`gaussianSparseRandomDesign;
gl = MMAMixedEffects`Private`gaussianLambdaFromTheta;
gv = MMAMixedEffects`Private`gaussianVarianceScale;
gc = MMAMixedEffects`Private`gaussianResidualCorrelationMatrix;
gb = MMAMixedEffects`Private`gaussianResidualBlocks;
go = MMAMixedEffects`Private`gaussianWhitenedObjective;
gchol = MMAMixedEffects`Private`geSafeCholesky;

raw = {
  {0., "a", 1.}, {1., "a", 3.}, {Missing["NA"], "b", 5.},
  {3., "b", Missing["NA"]}, {4., "b", 9.}
};
prep = ge[raw, {time, group}, <|
  "MissingDataMethod" -> "Exclude", "Weights" -> {1., 2., 1., 1., 4.},
  "LinearOffsetFunction" -> Function[{row, assoc}, .5 assoc[time]]|>];

VerificationTest[prep["KeptRowIndices"], {1, 2, 5},
  TestID -> "gaussian-engine-preprocess-drop"]
VerificationTest[prep["AdjustedResponse"], {1., 2.5, 7.},
  SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &),
  TestID -> "gaussian-engine-offset"]
VerificationTest[prep["Weights"], {1., 2., 4.},
  TestID -> "gaussian-engine-weights"]
VerificationTest[
  ge[raw, {time, group}, <|"MissingDataMethod" -> "Fail"|>], $Failed,
  TestID -> "gaussian-engine-missing-fail"]

numericMissing = {{1., 2.}, {Missing["NA"], 4.}, {5., 6.}};
meanPrep = ge[numericMissing, {x}, <|"MissingDataMethod" -> "MeanImpute"|>];
VerificationTest[meanPrep["Predictors"], {{1.}, {3.}, {5.}},
  TestID -> "gaussian-engine-mean-impute"]
VerificationTest[meanPrep["ImputedPositions"], {{2, 1}},
  TestID -> "gaussian-engine-imputation-audit"]

sparse = gs[{{1., 0.}, {1., 1.}, {1., 2.}, {1., 3.}}, {"a", "a", "b", "b"}];
VerificationTest[Head[sparse["DesignMatrix"]], SparseArray,
  TestID -> "gaussian-engine-random-design-sparse"]
VerificationTest[Dimensions[sparse["DesignMatrix"]], {4, 4},
  TestID -> "gaussian-engine-random-design-dimensions"]
VerificationTest[Total[Unitize[Normal[sparse["DesignMatrix"]]], {2}], {1, 2, 2, 2},
  TestID -> "gaussian-engine-random-design-pattern"]

VerificationTest[Normal[gl[{1., -.25, 0.}, 2]], {{1., 0.}, {-.25, 0.}},
  TestID -> "gaussian-engine-lambda-boundary"]
VerificationTest[gl[{-0.1}, 1], $Failed,
  TestID -> "gaussian-engine-lambda-rejects-negative-diagonal"]
VerificationTest[Dimensions[gl[{.7}, 1, 3]], {3, 3},
  TestID -> "gaussian-engine-lambda-group-expansion"]

(* Numerically assembled cross-products can be positive definite while their
   two triangles differ at machine roundoff.  The production factorization
   must accept the represented covariance rather than create holes in the
   likelihood surface. *)
roundoffMatrix = {{2., .3 + 4. 10.^-14}, {.3, 1.}};
roundoffCholesky = gchol[roundoffMatrix];
VerificationTest[
  MatrixQ[roundoffCholesky, NumericQ] &&
    Max[Abs[Transpose[roundoffCholesky].roundoffCholesky -
      (roundoffMatrix + Transpose[roundoffMatrix])/2.]] < 10.^-12,
  True, TestID -> "gaussian-engine-cholesky-roundoff-symmetrization"]

VerificationTest[
  gchol[{{2., .6}, {.3, 1.}}],
  $Failed, TestID -> "gaussian-engine-cholesky-rejects-material-asymmetry"]

covariate = {1., 2., 4.}; strata = {"a", "b", "a"};
VerificationTest[gv["Identity", covariate], {1., 1., 1.},
  TestID -> "gaussian-engine-variance-identity"]
VerificationTest[gv[<|"Type" -> "ByLevel", "Ratios" -> <|"b" -> 2.|>|>, covariate, strata],
  {1., 2., 1.}, TestID -> "gaussian-engine-variance-by-level"]
VerificationTest[gv[<|"Type" -> "Power", "Power" -> .5|>, covariate], {1., Sqrt[2.], 2.},
  SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &), TestID -> "gaussian-engine-variance-power"]
VerificationTest[gv[<|"Type" -> "Exponential", "Power" -> .1|>, covariate], Exp[.1 covariate],
  SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &), TestID -> "gaussian-engine-variance-exponential"]
VerificationTest[gv[<|"Type" -> "ConstantPower", "Constant" -> .5, "Power" -> 1.|>, covariate],
  {1.5, 2.5, 4.5}, TestID -> "gaussian-engine-variance-constant-power"]
VerificationTest[gv[<|"Type" -> "Product", "Factors" -> {
    <|"Type" -> "ByLevel", "Ratios" -> <|"b" -> 2.|>|>,
    <|"Type" -> "Power", "Power" -> 1.|>}|>, covariate, strata],
  {1., 4., 4.}, TestID -> "gaussian-engine-variance-product"]

VerificationTest[gc[<|"Type" -> "AR1", "Phi" -> .5|>, {1., 2., 3.}],
  {{1., .5, .25}, {.5, 1., .5}, {.25, .5, 1.}},
  SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &), TestID -> "gaussian-engine-ar1"]
VerificationTest[gc[<|"Type" -> "ContinuousAR1", "Phi" -> .5|>, {0., .5, 2.}],
  Outer[.5^Abs[#1 - #2] &, {0., .5, 2.}, {0., .5, 2.}],
  SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &), TestID -> "gaussian-engine-continuous-ar1"]
VerificationTest[gc[<|"Type" -> "CompoundSymmetry", "Rho" -> .2|>, Range[3]],
  ConstantArray[.2, {3, 3}] + .8 IdentityMatrix[3],
  SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &), TestID -> "gaussian-engine-compound-symmetry"]
VerificationTest[gc[<|"Type" -> "ARMA", "AR" -> {.5}, "MA" -> {}|>, Range[3]],
  {{1., .5, .25}, {.5, 1., .5}, {.25, .5, 1.}},
  SameTest -> (Max[Abs[#1 - #2]] < 10^-10 &), TestID -> "gaussian-engine-arma-special-case"]
VerificationTest[gc[<|"Type" -> "Exponential", "Range" -> 2.|>, {{0.}, {2.}}],
  {{1., Exp[-1.]}, {Exp[-1.], 1.}},
  SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &), TestID -> "gaussian-engine-spatial-exponential"]
VerificationTest[gc[<|"Type" -> "Gaussian", "Range" -> 2.|>, {{0.}, {2.}}],
  {{1., Exp[-1.]}, {Exp[-1.], 1.}},
  SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &), TestID -> "gaussian-engine-spatial-gaussian"]
VerificationTest[gc[<|"Type" -> "Spherical", "Range" -> 2.|>, {{0.}, {2.}}], IdentityMatrix[2],
  SameTest -> (Max[Abs[#1 - #2]] < 10^-12 &),
  TestID -> "gaussian-engine-spatial-spherical"]
VerificationTest[
  With[{largeBlock = gb[None, ConstantArray["one", 257], Automatic,
      1., ConstantArray[1., 257], ConstantArray[1., 257]]},
    AssociationQ[largeBlock] &&
      largeBlock["LargestResidualBlockSize"] === 257 &&
      TrueQ[largeBlock["DenseResidualBlockWarning"]]],
  True, TestID -> "gaussian-engine-large-dense-residual-block-diagnostic"]
unstructured = {{1., .3, .1}, {.3, 1., .2}, {.1, .2, 1.}};
VerificationTest[gc[<|"Type" -> "Unstructured", "Matrix" -> unstructured|>, Range[3]],
  unstructured, TestID -> "gaussian-engine-unstructured"]

(* Exact Woodbury evaluation compared with an intentionally dense test oracle. *)
t = N[Range[0, 5]]; x = Transpose[{ConstantArray[1., 6], t}];
y = 2. + .75 t + {.3, .15, -.1, -.25, -.1, .05};
groups = {1, 1, 1, 2, 2, 2};
zInfo = gs[ConstantArray[{1.}, 6], groups]; z = zInfo["DesignMatrix"];
lambda = gl[{.6}, 1, 2];
scales = gv["Identity", t];
blocks = gb[<|"Type" -> "AR1", "Phi" -> .25|>, groups, t, .5, scales, ConstantArray[1., 6]];
fitML = go[x, y, z, lambda, blocks, False];
fitREML = go[x, y, z, lambda, blocks, True];

blockDiagonalTest[mats_List] := ArrayFlatten@Table[
  If[i == j, mats[[i]], ConstantArray[0., Dimensions[mats[[i]]]]],
  {i, Length[mats]}, {j, Length[mats]}];
rDense = blockDiagonalTest[Lookup[blocks["Blocks"], "CovarianceMatrix"]];
lambdaAbsolute = blocks["ResidualScale"] Normal[lambda];
vDense = rDense + Normal[z].lambdaAbsolute.Transpose[lambdaAbsolute].Transpose[Normal[z]];
vi = Inverse[vDense]; infoDense = Transpose[x].vi.x;
betaDense = LinearSolve[infoDense, Transpose[x].vi.y];
resDense = y - x.betaDense; logDetV = Log[Det[vDense]];
nllMLDense = .5 (Length[y] Log[2. Pi] + logDetV + resDense.vi.resDense);
nllREMLDense = .5 ((Length[y] - Length[First[x]]) Log[2. Pi] + logDetV +
  Log[Det[infoDense]] + resDense.vi.resDense);

VerificationTest[fitML["Beta"], betaDense,
  SameTest -> (Max[Abs[#1 - #2]] < 10^-10 &), TestID -> "gaussian-engine-beta-dense-oracle"]
VerificationTest[fitML["NegativeLogLikelihood"], nllMLDense,
  SameTest -> (Abs[#1 - #2] < 10^-10 &), TestID -> "gaussian-engine-ml-dense-oracle"]
VerificationTest[
  With[{fast = go[x, y, z, lambda, blocks, False, False]},
    Abs[fast["NegativeLogLikelihood"] - fitML["NegativeLogLikelihood"]] < 10^-12 &&
      TrueQ[fast["Diagnostics"]["DiagnosticsDeferred"]]],
  True, TestID -> "gaussian-engine-deferred-diagnostics-preserve-objective"]
VerificationTest[fitREML["NegativeLogLikelihood"], nllREMLDense,
  SameTest -> (Abs[#1 - #2] < 10^-10 &), TestID -> "gaussian-engine-reml-dense-oracle"]
VerificationTest[fitML["Diagnostics"]["GlobalObservationCovarianceConstructed"], False,
  TestID -> "gaussian-engine-no-global-v"]
VerificationTest[fitML["Diagnostics"]["EvaluationSucceeded"], True,
  TestID -> "gaussian-engine-evaluation-succeeded"]
VerificationTest[Length[fitML["ConditionalModes"]], 2,
  TestID -> "gaussian-engine-conditional-mode-dimension"]
VerificationTest[fitML["Diagnostics"]["BoundaryDimension"], 0,
  TestID -> "gaussian-engine-interior-diagnostic"]

lambdaBoundary = gl[{0.}, 1, 2];
boundaryFit = go[x, y, z, lambdaBoundary, blocks, False];
VerificationTest[boundaryFit["Diagnostics"]["BoundaryDimension"], 2,
  TestID -> "gaussian-engine-boundary-diagnostic"]
VerificationTest[boundaryFit["ConditionalModes"], {0., 0.},
  TestID -> "gaussian-engine-zero-variance-modes"]

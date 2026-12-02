(* ::Package:: *)

(*
  NonlinearEngine.wl -- package-private Gaussian nonlinear mixed-model core.

  This module is deliberately independent of the fitted-model wrapper and of
  any outer optimizer.  Every objective evaluation is a pure function of its
  arguments: in particular there is no "last beta", "last b", or mutable
  conditional-mode cache.  Random effects are represented in the lme4 form

      psi_i = beta + A_i u,        u ~ N(0,I),

  where each A_i is sparse and already contains the relative covariance
  factor Lambda.  See lme4/src/external.cpp (prssUpdate and nlmerLaplace) and
  lme4/src/respModule.cpp (nlsResp).  Unlike the Gauss--Newton curvature used
  by that penalized least-squares iteration, nleConditionalComponents returns
  the exact observed Hessian, including the residual times the second
  derivative of the nonlinear mean.

  Correlation, heteroscedastic variance functions, and inverse-variance
  observation weights are delegated to the independently tested block
  primitives in GaussianEngine.wl.  No dense n-by-n marginal covariance is
  constructed here.
*)

BeginPackage["MMAMixedEffects`"];
Begin["`Private`"];

ClearAll[
  nleFiniteRealQ, nleFastRealArrayQ, nleRealMatrixQ, nleRealVectorQ,
  nleNumericArrayQ, nleCompileModel, nleVectorizableQ, nleBuildVectorized,
  nleEvaluateVectorized,
  nleEvaluateCompiled, nleRandomParameterDesign, nleResponseOffsets,
  nleResidualBlocks, nleResidualSolve, nleConditionalComponents,
  nleConditionalMode, nleLogDetSPD, nleLaplaceComponents,
  nleLaplaceMarginalNLL, nleHermiteRule, nleLogSumExp,
  nleRandomEffectComponents, nleAdaptiveGaussHermiteMarginalNLL,
  nleScalarNIntegrateMarginalNLL,
  nleFiniteDifferenceHessian, nleFixedCovariance, nleObjectiveValue
];

nleFiniteRealQ[x_] := Quiet[TrueQ[NumericQ[N[x]] && Im[N[x]] == 0 &&
    -Infinity < N[x] < Infinity]];
(* Array-level validation: one packing attempt instead of an elementwise
   predicate.  Arrays that do not pack fall back to the elementwise test, so
   the set of accepted arrays is unchanged. *)
nleFastRealArrayQ[a_] := Module[{values, packed},
  values = Which[
    Head[a] === SparseArray, Flatten[{a["NonzeroValues"], a["Background"]}],
    ListQ[a], a,
    True, Return[False]];
  If[values === {}, Return[True]];
  packed = Quiet[Developer`ToPackedArray[N[values]]];
  Developer`PackedArrayQ[packed, Real] &&
    TrueQ[Total[Abs[packed], Infinity] < Infinity]
];
nleRealMatrixQ[m_] := MatrixQ[m] &&
  (nleFastRealArrayQ[m] || MatrixQ[m, nleFiniteRealQ]);
nleRealVectorQ[v_] := VectorQ[v] &&
  (nleFastRealArrayQ[v] || VectorQ[v, nleFiniteRealQ]);

nleNumericArrayQ[x_] := ArrayQ[x] && (nleFastRealArrayQ[x] || ArrayQ[x, _, nleFiniteRealQ]);

(* Whole-vector evaluation of the model.
   An expression built only from numbers, the listed symbols, and System`
   functions that are both Listable and NumericFunction evaluates elementwise
   when its symbols are replaced by equal-length vectors.  For such models all
   observations can be evaluated in one pass instead of one ReplaceAll per
   observation.  Anything else (If, Piecewise, user functions, Derivative
   objects, non-symbol rule left sides) keeps the per-observation path. *)
$nleUseVectorizedEvaluation = True;

nleVectorizableQ[x_?NumericQ, _List] := True;
nleVectorizableQ[s_Symbol, symbols_List] := MemberQ[symbols, s];
nleVectorizableQ[h_Symbol[args___], symbols_List] :=
  Context[h] === "System`" && MemberQ[Attributes[h], Listable] &&
    MemberQ[Attributes[h], NumericFunction] &&
    AllTrue[{args}, nleVectorizableQ[#, symbols] &];
nleVectorizableQ[_, _List] := False;

nleBuildVectorized[expression_, gradient_List, hessian_List, parameters_List,
    observationRules_List] := Module[{lhs, used, columns},
  If[observationRules === {} ||
      !AllTrue[observationRules, MatchQ[#, {HoldPattern[Rule[_Symbol, _]] ..}] &],
    Return[None]];
  lhs = observationRules[[1, All, 1]];
  If[!DuplicateFreeQ[lhs] || Intersection[lhs, parameters] =!= {} ||
      !AllTrue[observationRules, #[[All, 1]] === lhs &], Return[None]];
  used = Select[lhs, !FreeQ[{expression, gradient, hessian}, #] &];
  If[!AllTrue[Flatten[{expression, gradient, hessian}],
      nleVectorizableQ[#, Join[parameters, used]] &], Return[None]];
  columns = Table[
    observationRules[[All, First[FirstPosition[lhs, symbol]], 2]], {symbol, used}];
  If[!AllTrue[columns, nleFastRealArrayQ], Return[None]];
  <|"Value" -> expression, "Gradient" -> gradient, "Hessian" -> hessian,
    (* Covariate values are substituted as given (packing changes storage, not
       values).  Applying N first would change discontinuous functions of
       exact data, such as Floor[100 t] with t = 29/100. *)
    "CovariateRules" -> MapThread[#1 -> Developer`ToPackedArray[#2] &,
      {used, columns}]|>
];

(* Returns {mean without offset, n-by-p gradient, n-by-p-by-p Hessian}, or
   $Failed when any piece is not a finite machine-real array of the expected
   shape; the caller then uses the per-observation reference path. *)
nleEvaluateVectorized[vectorized_Association, parameters_List, psi_List,
    n_Integer, secondQ_] := Module[
  {p = Length[parameters], rules, spread, mu, gradient, hessian},
  rules = Join[Thread[parameters -> Transpose[psi]], vectorized["CovariateRules"]];
  spread[v_] := If[ListQ[v], v, ConstantArray[v, n]];
  mu = Quiet[Check[N[spread[vectorized["Value"] /. rules]], $Failed]];
  gradient = Quiet[Check[
    N[Transpose[spread /@ (vectorized["Gradient"] /. rules)]], $Failed]];
  hessian = If[secondQ, Quiet[Check[
    N[Transpose[Map[spread, vectorized["Hessian"] /. rules, {2}], {2, 3, 1}]],
    $Failed]], {}];
  If[MemberQ[{mu, gradient, hessian}, $Failed] ||
      !nleFastRealArrayQ[mu] || Dimensions[mu] =!= {n} ||
      !nleFastRealArrayQ[gradient] || Dimensions[gradient] =!= {n, p} ||
      (secondQ && (!nleFastRealArrayQ[hessian] ||
        Dimensions[hessian] =!= {n, p, p})), $Failed, {mu, gradient, hessian}]
];

(* Symbolic differentiation is done once, before numerical optimization.
   observationRules replace covariates only; parameter symbols remain free. *)
nleCompileModel[expression_, parameters_List, observationRules_List] := Module[
  {gradient, hessian, values, gradients, hessians, forbidden},
  If[parameters === {} || !DuplicateFreeQ[parameters] ||
      !AllTrue[parameters, Head[#] === Symbol &] ||
      !AllTrue[observationRules, MatchQ[#, {(_Rule | _RuleDelayed) ...}] &],
    Return[Failure["InvalidNonlinearModelSpecification", <||>]]];
  gradient = Quiet[Check[D[expression, #] & /@ parameters, $Failed]];
  hessian = Quiet[Check[Table[D[expression, parameters[[j]], parameters[[k]]],
      {j, Length[parameters]}, {k, Length[parameters]}], $Failed]];
  If[MemberQ[{gradient, hessian}, $Failed],
    Return[Failure["NonlinearDerivativeFailure", <||>]]];
  values = Quiet[Check[expression /. # & /@ observationRules, $Failed]];
  gradients = Quiet[Check[(gradient /. #) & /@ observationRules, $Failed]];
  hessians = Quiet[Check[(hessian /. #) & /@ observationRules, $Failed]];
  If[MemberQ[{values, gradients, hessians}, $Failed],
    Return[Failure["NonlinearObservationSubstitutionFailure", <||>]]];
  forbidden = DeleteDuplicates@Cases[{values, gradients, hessians},
    s_Symbol /; Context[s] =!= "System`" && !MemberQ[parameters, s], Infinity];
  <|"ModelExpression" -> expression, "ParameterSymbols" -> parameters,
    "ObservationCount" -> Length[observationRules],
    "ValueExpressions" -> values, "GradientExpressions" -> gradients,
    "HessianExpressions" -> hessians,
    "Vectorized" -> nleBuildVectorized[expression, gradient, hessian,
      parameters, observationRules],
    "UnresolvedSymbols" -> forbidden|>
];

(* structures are associations with Parameters (or ParameterIndices),
   GroupIndex, GroupCount, Lambda, and optional Regressors.  Each structure
   receives its own columns, so crossed and nested factors are represented by
   the same sparse construction.  For row i, diag(regressor_i).Lambda maps a
   spherical group effect into the selected nonlinear parameters. *)
nleRandomParameterDesign[parameters_List, structures_List, n_Integer?Positive] := Module[
  {p = Length[parameters], normalized, widths, starts, total, designs},
  normalized = Map[Function[structure, Module[
      {indices, selected, groupIndex, groupCount, lambda, regressors, k},
      If[!AssociationQ[structure], Return[$Failed]];
      selected = Lookup[structure, "Parameters", Missing["Absent"]];
      indices = Lookup[structure, "ParameterIndices", Automatic];
      If[indices === Automatic,
        If[!ListQ[selected], Return[$Failed]];
        indices = (FirstCase[Range[p], j_ /; parameters[[j]] === #,
            Missing["NotFound"]]) & /@ selected];
      If[!VectorQ[indices, IntegerQ] || indices === {} ||
          Min[indices] < 1 || Max[indices] > p || !DuplicateFreeQ[indices],
        Return[$Failed]];
      k = Length[indices];
      groupIndex = Lookup[structure, "GroupIndex", Missing["Absent"]];
      groupCount = Lookup[structure, "GroupCount",
        If[ListQ[groupIndex] && groupIndex =!= {}, Max[groupIndex], Missing["Absent"]]];
      lambda = Lookup[structure, "Lambda", IdentityMatrix[k]];
      regressors = Lookup[structure, "Regressors", ConstantArray[1., {n, k}]];
      If[!VectorQ[groupIndex, IntegerQ] || Length[groupIndex] =!= n ||
          !IntegerQ[groupCount] || groupCount < 1 || Min[groupIndex] < 1 ||
          Max[groupIndex] > groupCount || !nleRealMatrixQ[Normal[lambda]] ||
          Dimensions[lambda] =!= {k, k} || !nleRealMatrixQ[regressors] ||
          Dimensions[regressors] =!= {n, k}, Return[$Failed]];
      Join[structure, <|"ParameterIndices" -> indices, "GroupIndex" -> groupIndex,
        "GroupCount" -> groupCount, "Lambda" -> SparseArray[N[lambda]],
        "Regressors" -> N[regressors], "TermsPerGroup" -> k,
        "ColumnWidth" -> groupCount k|>]
    ]], structures];
  If[structures === {} || MemberQ[normalized, $Failed],
    Return[Failure["InvalidRandomParameterStructure", <||>]]];
  widths = Lookup[normalized, "ColumnWidth"];
  starts = Most[FoldList[Plus, 1, widths]]; total = Total[widths];
  normalized = MapThread[Append[#1, "ColumnRange" ->
      Range[#2, #2 + #1["ColumnWidth"] - 1]] &, {normalized, starts}];
  designs = Table[Module[{rules},
      rules = Flatten@MapThread[Function[{structure, start}, Module[
          {indices = structure["ParameterIndices"], gi = structure["GroupIndex"][[i]],
           k = structure["TermsPerGroup"], lambda = Normal[structure["Lambda"]],
           reg = structure["Regressors"][[i]]},
          Flatten@Table[
            {indices[[a]], start + (gi - 1) k + b - 1} -> reg[[a]] lambda[[a, b]],
            {a, k}, {b, k}]
        ]], {normalized, starts}];
      SparseArray[Select[rules, Last[#] != 0. &], {p, total}]
    ], {i, n}];
  <|"ObservationParameterDesign" -> designs,
    "SphericalRandomEffectCount" -> total, "Structures" -> normalized,
    "ParameterCount" -> p, "ObservationCount" -> n|>
];

nleResponseOffsets[offset_, n_Integer?NonNegative] := Which[
  offset === Automatic || offset === None, ConstantArray[0., n],
  nleFiniteRealQ[offset], ConstantArray[N[offset], n],
  nleRealVectorQ[offset] && Length[offset] == n, N[offset],
  True, Failure["InvalidNonlinearResponseOffset", <|"Value" -> offset|>]
];

(* Convenience bridge to GaussianEngine.  weights are inverse variances and
   varianceSpec returns relative residual standard deviations, as in nlme. *)
nleResidualBlocks[correlationSpec_, groups_List, correlationCovariate_, sigma_,
    varianceSpec_, varianceCovariate_List, strata_: Automatic,
    weights_: Automatic] := Module[{n = Length[groups], scales, w},
  If[Length[DownValues[gaussianVarianceScale]] == 0 ||
      Length[DownValues[gaussianResidualBlocks]] == 0,
    Return[Failure["GaussianEngineNotLoaded", <||>]]];
  If[Length[varianceCovariate] =!= n, Return[Failure["InvalidResidualInputs", <||>]]];
  w = Which[weights === Automatic || weights === None, ConstantArray[1., n],
    nleFiniteRealQ[weights], ConstantArray[N[weights], n],
    nleRealVectorQ[weights] && Length[weights] == n, N[weights],
    True, Return[Failure["InvalidObservationWeights", <||>]]];
  scales = gaussianVarianceScale[varianceSpec, varianceCovariate, strata];
  If[scales === $Failed, Return[Failure["InvalidVarianceFunction", <||>]]];
  With[{result = gaussianResidualBlocks[correlationSpec, groups,
      correlationCovariate, N[sigma], scales, w]},
    If[result === $Failed, Failure["InvalidResidualCovariance", <||>], result]]
];

(* Apply block R^-1 without assembling a global R.  Vector and matrix right
   sides are both supported. *)
nleResidualSolve[a_, residualBlocks_Association] := Module[
  {blocks = Lookup[residualBlocks, "Blocks", {}], result, idx, solved,
   failure = None},
  If[blocks === {} || Length[a] =!= Lookup[residualBlocks, "ObservationCount", -1],
    Return[Failure["ResidualBlockDimensionMismatch", <||>]]];
  If[ListQ[Lookup[residualBlocks, "DiagonalStandardDeviations", None]],
    Return[N[N[a]/residualBlocks["DiagonalStandardDeviations"]^2]]];
  result = ConstantArray[0., Dimensions[a]];
  Do[
    idx = block["Rows"];
    solved = Quiet[Check[LinearSolve[block["CovarianceMatrix"], N[a[[idx]]]], $Failed]];
    If[solved === $Failed,
      failure = Failure["ResidualBlockSolveFailure", <||>]; Break[]];
    result[[idx]] = solved,
    {block, blocks}];
  If[FailureQ[failure], Return[failure]];
  N[result]
];

nleEvaluateCompiled[compiled_Association, beta_List, u_List, parameterDesign_List,
    responseOffset_: Automatic, computeSecondDerivatives_: True] := Module[
  {parameters = Lookup[compiled, "ParameterSymbols", {}],
   n = Lookup[compiled, "ObservationCount", -1], p, q = Length[u], offsets,
   psi, replacements, mu, gradientParameter, hessianParameter, jacobianU,
   vectorized = Lookup[compiled, "Vectorized", None], fast = $Failed,
   hessianU, values = compiled["ValueExpressions"],
   gradients = compiled["GradientExpressions"], hessians = compiled["HessianExpressions"]},
  p = Length[parameters];
  If[Length[beta] =!= p || Length[parameterDesign] =!= n ||
      !AllTrue[parameterDesign, Dimensions[#] === {p, q} &] ||
      !VectorQ[Join[N[beta], N[u]], nleFiniteRealQ],
    Return[Failure["NonlinearEvaluationDimensionMismatch", <||>]]];
  offsets = nleResponseOffsets[responseOffset, n]; If[FailureQ[offsets], Return[offsets]];
  psi = N[beta + #.N[u]] & /@ parameterDesign;
  If[TrueQ[$nleUseVectorizedEvaluation] && AssociationQ[vectorized] && n > 0,
    fast = nleEvaluateVectorized[vectorized, parameters, psi, n,
      TrueQ[computeSecondDerivatives]]];
  If[fast =!= $Failed,
    mu = fast[[1]] + offsets; gradientParameter = fast[[2]];
    hessianParameter = fast[[3]],
    replacements = Thread[parameters -> #] & /@ psi;
    mu = Quiet[Check[N[MapThread[ReplaceAll, {values, replacements}]] + offsets, $Failed]];
    gradientParameter = Quiet[Check[
      N[MapThread[ReplaceAll, {gradients, replacements}]], $Failed]];
    hessianParameter = If[TrueQ[computeSecondDerivatives], Quiet[Check[
      N[MapThread[ReplaceAll, {hessians, replacements}]], $Failed]], {}]];
  If[MemberQ[{mu, gradientParameter, hessianParameter}, $Failed] ||
      !nleRealVectorQ[mu] || !nleRealMatrixQ[gradientParameter] ||
      (TrueQ[computeSecondDerivatives] && !nleNumericArrayQ[hessianParameter]),
    Return[Failure["NonlinearModelNonNumeric", <||>]]];
  (* Row i of the random-effect Jacobian is gradient_i . design_i.  It is
     formed for all observations as one sparse product W . D, where D stacks
     the p-by-q designs and W places gradient_i in row i.  A dense vector must
     not be multiplied directly into a sparse matrix here: in Wolfram 15.0.1
     that kernel routine checks its result for overflow starting one element
     before the result buffer, which is an invalid read (a kernel crash) when
     the buffer begins a memory page.  Sparse-sparse products do not use it. *)
  jacobianU = If[q == 0 || n == 0, SparseArray[{}, {n, q}],
    SparseArray[Transpose[{Flatten[Transpose[ConstantArray[Range[n], p]]],
          Range[n p]}] -> Flatten[N[gradientParameter]], {n, n p}] .
      SparseArray[Join @@ parameterDesign]];
  hessianU = If[TrueQ[computeSecondDerivatives],
    MapThread[Transpose[#1].#2.#1 &, {parameterDesign, hessianParameter}], {}];
  <|"Mean" -> mu, "ParameterValues" -> psi,
    "ParameterGradient" -> gradientParameter,
    "ParameterHessian" -> hessianParameter,
    "RandomJacobian" -> jacobianU,
    "RandomHessians" -> N[hessianU], "ResponseOffset" -> offsets|>
];

(* Exact negative joint log density for Gaussian response and spherical u.
   If s=R^-1(y-mu), the observed Hessian is
      I + J^T R^-1 J - Sum_i s_i Hessian(mu_i).
   The last term is absent from a Gauss--Newton approximation. *)
nleConditionalComponents[compiled_Association, beta_List, u_List, response_List,
    parameterDesign_List, residualBlocks_Association,
    responseOffset_: Automatic, curvatureType_: "Observed"] := Module[
  {n = Length[response], q = Length[u], evaluated, residual, solvedResidual,
   jacobian, solvedJacobian, meanHessians, gradient, hessian, quadratic,
   objective, logDetR, curvature},
  If[!nleRealVectorQ[response] ||
      Lookup[compiled, "ObservationCount", -1] =!= n,
    Return[Failure["InvalidNonlinearResponse", <||>]]];
  If[!MemberQ[{"Observed", "GaussNewton"}, curvatureType],
    Return[Failure["InvalidNonlinearCurvature", <|"Curvature" -> curvatureType|>]]];
  evaluated = nleEvaluateCompiled[compiled, beta, u, parameterDesign,
    responseOffset, curvatureType === "Observed"];
  If[FailureQ[evaluated], Return[evaluated]];
  residual = N[response - evaluated["Mean"]];
  solvedResidual = nleResidualSolve[residual, residualBlocks];
  jacobian = evaluated["RandomJacobian"];
  solvedJacobian = nleResidualSolve[Normal[jacobian], residualBlocks];
  If[FailureQ[solvedResidual] || FailureQ[solvedJacobian],
    Return[Failure["NonlinearResidualSolveFailure", <||>]]];
  meanHessians = evaluated["RandomHessians"];
  quadratic = residual.solvedResidual;
  logDetR = Lookup[residualBlocks, "LogDeterminant", Missing["Absent"]];
  If[!nleFiniteRealQ[logDetR], Return[Failure["InvalidResidualLogDeterminant", <||>]]];
  objective = .5 (n Log[2. Pi] + logDetR + quadratic +
      q Log[2. Pi] + N[u].N[u]);
  gradient = N[-Transpose[jacobian].solvedResidual + u];
  curvature = If[curvatureType === "GaussNewton" || q == 0,
    ConstantArray[0., {q, q}],
    Sum[solvedResidual[[i]] meanHessians[[i]], {i, n}]];
  hessian = N[IdentityMatrix[q] + Transpose[jacobian].solvedJacobian - curvature];
  hessian = SparseArray[(hessian + Transpose[hessian])/2.];
  <|"Objective" -> N[objective], "NegativeJointLogDensity" -> N[objective],
    "Mean" -> evaluated["Mean"], "Residuals" -> residual,
    "SolvedResiduals" -> solvedResidual, "Gradient" -> gradient,
    "Hessian" -> hessian, "GaussNewtonHessian" ->
      SparseArray[IdentityMatrix[q] + Transpose[jacobian].solvedJacobian],
    "SecondDerivativeCorrection" -> SparseArray[-curvature],
    "RandomJacobian" -> jacobian, "RandomMeanHessians" -> meanHessians,
    "ParameterValues" -> evaluated["ParameterValues"],
    "Curvature" -> curvatureType,
    "LogDetResidualCovariance" -> N[logDetR], "QuadraticForm" -> N[quadratic]|>
];

Options[nleConditionalMode] = {MaxIterations -> 120, "Tolerance" -> 10.^-9,
  "InitialDamping" -> 10.^-8, "MaximumDampingAttempts" -> 14,
  "MinimumStepFactor" -> 2.^-18, "Curvature" -> "Observed"};

nleConditionalMode[compiled_Association, beta_List, initialU_List, response_List,
    parameterDesign_List, residualBlocks_Association,
    responseOffset : Except[_Rule | _RuleDelayed],
    OptionsPattern[]] := Module[
  {u = N[initialU], comp, candidateComp, step, candidate, q = Length[initialU],
   tolerance = N[OptionValue["Tolerance"]], damping0 = N[OptionValue["InitialDamping"]],
   damping, factor, accepted, directionFound, iterations = 0, converged = False,
   convergenceLevel = "NotConverged", gradientNorm = Infinity,
   curvature = OptionValue["Curvature"], stepHessian},
  If[!MemberQ[{"Observed", "GaussNewton"}, curvature],
    Return[Failure["InvalidNonlinearCurvature", <|"Curvature" -> curvature|>]]];
  If[q == 0,
    comp = nleConditionalComponents[compiled, beta, {}, response, parameterDesign,
      residualBlocks, responseOffset, curvature];
    Return[If[FailureQ[comp], comp, Join[comp, <|"Mode" -> {}, "Iterations" -> 0,
      "Converged" -> True, "ConvergenceLevel" -> "Requested",
      "GradientNorm" -> 0.|>]]]];
  Do[
    iterations = iteration;
    comp = nleConditionalComponents[compiled, beta, u, response, parameterDesign,
      residualBlocks, responseOffset, curvature];
    If[FailureQ[comp], Return[comp]];
    gradientNorm = Norm[comp["Gradient"], Infinity];
    If[gradientNorm <= tolerance*(1. + Norm[u, Infinity]), converged = True; Break[]];
    damping = damping0; directionFound = False;
    stepHessian = If[curvature === "GaussNewton",
      comp["GaussNewtonHessian"], comp["Hessian"]];
    Do[
      step = Quiet[Check[-LinearSolve[stepHessian +
          damping IdentityMatrix[q], comp["Gradient"]], $Failed]];
      If[step =!= $Failed && nleRealVectorQ[step] &&
          comp["Gradient"].step < 0., directionFound = True; Break[]];
      damping = Max[10. damping, 10.^-12],
      {OptionValue["MaximumDampingAttempts"]}];
    If[!directionFound,
      Return[Failure["NonlinearConditionalDirectionFailure",
        <|"Iteration" -> iteration, "GradientNorm" -> gradientNorm|>]]];
    factor = 1.; accepted = False;
    While[factor >= OptionValue["MinimumStepFactor"] && !accepted,
      candidate = N[u + factor step];
      candidateComp = nleConditionalComponents[compiled, beta, candidate, response,
        parameterDesign, residualBlocks, responseOffset, curvature];
      If[!FailureQ[candidateComp] && candidateComp["Objective"] <=
          comp["Objective"] + 10.^-4 factor comp["Gradient"].step,
        u = candidate; comp = candidateComp; accepted = True,
        factor /= 2.]];
    If[!accepted,
      Return[Failure["NonlinearConditionalLineSearchFailure",
        <|"Iteration" -> iteration, "GradientNorm" -> gradientNorm|>]]],
    {iteration, OptionValue[MaxIterations]}];
  comp = nleConditionalComponents[compiled, beta, u, response, parameterDesign,
    residualBlocks, responseOffset, curvature];
  If[FailureQ[comp], Return[comp]];
  gradientNorm = Norm[comp["Gradient"], Infinity];
  convergenceLevel = Which[
    gradientNorm <= tolerance*(1. + Norm[u, Infinity]), "Requested",
    gradientNorm <= 10.*tolerance*(1. + Norm[u, Infinity]), "Relaxed",
    True, "NotConverged"];
  converged = convergenceLevel =!= "NotConverged";
  Join[comp, <|"Mode" -> u, "Iterations" -> iterations,
    "Converged" -> converged, "ConvergenceLevel" -> convergenceLevel,
    "GradientNorm" -> gradientNorm|>]
];

nleConditionalMode[compiled_Association, beta_List, initialU_List, response_List,
    parameterDesign_List, residualBlocks_Association,
    options : OptionsPattern[]] :=
  nleConditionalMode[compiled, beta, initialU, response, parameterDesign,
    residualBlocks, Automatic, options];

nleLogDetSPD[m_] := Module[{ch = Quiet[Check[CholeskyDecomposition[N[m]], $Failed]]},
  If[ch === $Failed, Failure["NonPositiveDefiniteNonlinearHessian", <||>],
    N[2. Total[Log[Abs[Diagonal[ch]]]]]]
];

Options[nleLaplaceComponents] = Options[nleConditionalMode];

nleLaplaceComponents[compiled_Association, beta_List, initialU_List, response_List,
    parameterDesign_List, residualBlocks_Association,
    responseOffset : Except[_Rule | _RuleDelayed],
    OptionsPattern[]] := Module[{mode, logDet, q = Length[initialU], nll,
      curvature = OptionValue["Curvature"], laplaceHessian},
  mode = nleConditionalMode[compiled, beta, initialU, response, parameterDesign,
    residualBlocks, responseOffset, MaxIterations -> OptionValue[MaxIterations],
    "Tolerance" -> OptionValue["Tolerance"],
    "InitialDamping" -> OptionValue["InitialDamping"],
    "MaximumDampingAttempts" -> OptionValue["MaximumDampingAttempts"],
    "MinimumStepFactor" -> OptionValue["MinimumStepFactor"],
    "Curvature" -> curvature];
  If[FailureQ[mode], Return[mode]];
  If[!TrueQ[mode["Converged"]],
    Return[Failure["NonlinearConditionalModeDidNotConverge",
      <|"Iterations" -> mode["Iterations"], "GradientNorm" -> mode["GradientNorm"]|>]]];
  laplaceHessian = If[curvature === "GaussNewton",
    mode["GaussNewtonHessian"], mode["Hessian"]];
  logDet = nleLogDetSPD[laplaceHessian]; If[FailureQ[logDet], Return[logDet]];
  nll = N[mode["Objective"] + .5 logDet - .5 q Log[2. Pi]];
  Join[mode, <|"NegativeLogLikelihood" -> nll, "LogLikelihood" -> -nll,
    "Approximation" -> "Laplace", "LaplaceCurvature" -> curvature,
    "LogDetConditionalHessian" -> logDet|>]
];

nleLaplaceComponents[compiled_Association, beta_List, initialU_List, response_List,
    parameterDesign_List, residualBlocks_Association,
    options : OptionsPattern[]] :=
  nleLaplaceComponents[compiled, beta, initialU, response, parameterDesign,
    residualBlocks, Automatic, options];

nleLaplaceMarginalNLL[compiled_Association, beta_List, initialU_List, response_List,
    parameterDesign_List, residualBlocks_Association,
    responseOffset : Except[_Rule | _RuleDelayed],
    options : OptionsPattern[nleLaplaceComponents]] := Module[{fit},
  fit = nleLaplaceComponents[compiled, beta, initialU, response, parameterDesign,
    residualBlocks, responseOffset, options];
  If[FailureQ[fit], fit, fit["NegativeLogLikelihood"]]
];

nleLaplaceMarginalNLL[compiled_Association, beta_List, initialU_List, response_List,
    parameterDesign_List, residualBlocks_Association,
    options : OptionsPattern[nleLaplaceComponents]] :=
  nleLaplaceMarginalNLL[compiled, beta, initialU, response, parameterDesign,
    residualBlocks, Automatic, options];

(* Reuse GeneralizedEngine's Golub--Welsch Hermite rule and log-sum-exp when
   that module is loaded; exact local equivalents keep this module testable in
   isolation. *)
nleHermiteRule[order_Integer?Positive] := nleHermiteRule[order] = Module[
  {j, values, vectors, ordering},
  If[Length[DownValues[geHermiteRule]] > 0, Return[geHermiteRule[order]]];
  If[order == 1, Return[{{0.}, {Sqrt[Pi]}}]];
  j = SparseArray[{Band[{1, 2}] -> Sqrt[Range[order - 1]/2.],
      Band[{2, 1}] -> Sqrt[Range[order - 1]/2.]}, {order, order}];
  {values, vectors} = Eigensystem[N[j]]; ordering = Ordering[values];
  {values[[ordering]], Sqrt[Pi] vectors[[ordering, 1]]^2}
];

nleLogSumExp[values_List] := If[Length[DownValues[geLogSumExp]] > 0,
  geLogSumExp[values], With[{m = Max[values]},
    If[m === -Infinity, -Infinity, m + Log[Total[Exp[values - m]]]]]];

(* Make one incidence row per residual covariance block.  Random-effect
   columns occurring anywhere in the same block must be integrated together;
   columns in different connected components have an exactly factorized
   likelihood and independent N(0,1) priors.  GeneralizedEngine's tested
   sparse graph routine is reused when available. *)
nleRandomEffectComponents[parameterDesign_List, residualBlocks_Association] := Module[
  {q, blocks = Lookup[residualBlocks, "Blocks", {}], incidenceRules, incidence,
   activeColumns, block},
  If[parameterDesign === {} || blocks === {},
    Return[Failure["InvalidNonlinearComponentStructure", <||>]]];
  q = Last[Dimensions[First[parameterDesign]]];
  If[q == 0, Return[{}]];
  incidenceRules = Flatten@Table[
    block = blocks[[blockIndex]];
    activeColumns = DeleteDuplicates@Flatten@Table[
      Cases[ArrayRules[parameterDesign[[row]]],
        ({_Integer, column_Integer} -> _) :> column],
      {row, block["Rows"]}];
    ({blockIndex, #} -> 1.) & /@ activeColumns,
    {blockIndex, Length[blocks]}];
  incidence = SparseArray[incidenceRules, {Length[blocks], q}];
  If[Length[DownValues[geRandomEffectComponents]] > 0,
    geRandomEffectComponents[incidence]["RandomEffectIndices"],
    {Range[q]}]
];

Options[nleAdaptiveGaussHermiteMarginalNLL] = Join[Options[nleConditionalMode],
  {"QuadratureOrder" -> 7, "MaxQuadraturePoints" -> 200000,
   "ComponentFactorization" -> True}];

nleAdaptiveGaussHermiteMarginalNLL[compiled_Association, beta_List,
    initialU_List, response_List, parameterDesign_List,
    residualBlocks_Association,
    responseOffset : Except[_Rule | _RuleDelayed],
    OptionsPattern[]] := Module[
  {order = OptionValue["QuadratureOrder"], maxPoints = OptionValue["MaxQuadraturePoints"],
   factor = TrueQ[OptionValue["ComponentFactorization"]], mode,
   q = Length[initialU], pointCount, nodes, nodeWeights, tuples, chol,
   logJacobian, logTerms, point, u, comp, components, cols, localHessian,
   localLogIntegrals = {}, localLogIntegral, totalPointCount = 0,
   quadratureFailure = None},
  If[!IntegerQ[order] || order < 1 || !IntegerQ[maxPoints] || maxPoints < 1,
    Return[Failure["InvalidNonlinearQuadratureSpecification", <||>]]];
  mode = nleConditionalMode[compiled, beta, initialU, response, parameterDesign,
    residualBlocks, responseOffset, MaxIterations -> OptionValue[MaxIterations],
    "Tolerance" -> OptionValue["Tolerance"],
    "InitialDamping" -> OptionValue["InitialDamping"],
    "MaximumDampingAttempts" -> OptionValue["MaximumDampingAttempts"],
    "MinimumStepFactor" -> OptionValue["MinimumStepFactor"]];
  If[FailureQ[mode], Return[mode]];
  If[!TrueQ[mode["Converged"]],
    Return[Failure["NonlinearConditionalModeDidNotConverge", <||>]]];
  If[q == 0, Return[N[mode["Objective"]]]];
  components = If[factor,
    nleRandomEffectComponents[parameterDesign, residualBlocks], {Range[q]}];
  If[FailureQ[components], Return[components]];
  {nodes, nodeWeights} = nleHermiteRule[order];
  Do[
    cols = components[[componentIndex]]; pointCount = order^Length[cols];
    totalPointCount += pointCount;
    If[pointCount > maxPoints,
      quadratureFailure = Failure["NonlinearQuadratureGridTooLarge",
      <|"Component" -> componentIndex, "Dimension" -> Length[cols],
        "Order" -> order, "PointCount" -> pointCount,
        "TotalPointCountSoFar" -> totalPointCount,
        "MaxQuadraturePoints" -> maxPoints|>]; Break[]];
    localHessian = Normal[mode["Hessian"][[cols, cols]]];
    chol = Quiet[Check[CholeskyDecomposition[localHessian], $Failed]];
    If[chol === $Failed,
      quadratureFailure = Failure["NonPositiveDefiniteNonlinearHessian",
        <|"Component" -> componentIndex|>]; Break[]];
    logJacobian = .5 Length[cols] Log[2.] -
      Total[Log[Abs[Diagonal[chol]]]];
    tuples = Tuples[Range[order], Length[cols]];
    logTerms = Table[
      point = nodes[[tuple]]; u = mode["Mode"];
      u[[cols]] = N[mode["Mode"][[cols]] + Sqrt[2.] LinearSolve[chol, point]];
      comp = nleConditionalComponents[compiled, beta, u, response, parameterDesign,
        residualBlocks, responseOffset];
      If[FailureQ[comp], -Infinity,
        Total[Log[nodeWeights[[tuple]]]] + Total[point^2] -
          (comp["Objective"] - mode["Objective"])],
      {tuple, tuples}];
    If[AllTrue[logTerms, # === -Infinity &],
      quadratureFailure = Failure["NonlinearQuadratureEvaluationFailure",
        <|"Component" -> componentIndex|>]; Break[]];
    localLogIntegral = logJacobian + nleLogSumExp[logTerms];
    AppendTo[localLogIntegrals, localLogIntegral],
    {componentIndex, Length[components]}];
  If[FailureQ[quadratureFailure], Return[quadratureFailure]];
  N[mode["Objective"] - Total[localLogIntegrals]]
];

nleAdaptiveGaussHermiteMarginalNLL[compiled_Association, beta_List,
    initialU_List, response_List, parameterDesign_List,
    residualBlocks_Association, options : OptionsPattern[]] :=
  nleAdaptiveGaussHermiteMarginalNLL[compiled, beta, initialU, response,
    parameterDesign, residualBlocks, Automatic, options];

(* A deliberately slow scalar oracle for validation, never used by fitting.
   The integral is centred and evaluated relative to the mode; integrating the
   raw, very small density can otherwise make an adaptive rule miss a narrow
   peak completely. *)
nleScalarNIntegrateMarginalNLL[jointObjective_, initial_: 0.] := Module[
  {objective, minimum, mode, atMode, ratioIntegral},
  objective[t_?NumericQ] := nleObjectiveValue[jointObjective, {N[t]}];
  minimum = Quiet[Check[FindMinimum[objective[t], {t, N[initial]},
      Method -> "PrincipalAxis", MaxIterations -> 1000], $Failed]];
  If[minimum === $Failed || !MatchQ[minimum, {_?nleFiniteRealQ, {(_Rule) ..}}],
    Return[Failure["NonlinearScalarModeFailure", <||>]]];
  mode = N[t /. Last[minimum]]; atMode = N[First[minimum]];
  ratioIntegral = Quiet[Check[NIntegrate[
      Exp[-(objective[t] - atMode)], {t, -Infinity, mode, Infinity},
      Method -> "GlobalAdaptive", AccuracyGoal -> 10, PrecisionGoal -> 10,
      MaxRecursion -> 30], $Failed]];
  If[ratioIntegral === $Failed || !nleFiniteRealQ[ratioIntegral] || ratioIntegral <= 0.,
    Failure["NonlinearScalarIntegrationFailure", <||>],
    N[atMode - Log[ratioIntegral]]]
];

nleObjectiveValue[objective_, point_List] := Module[{value = Quiet[Check[objective[N[point]], $Failed]]},
  If[AssociationQ[value], value = Lookup[value, "NegativeLogLikelihood", $Failed]];
  If[nleFiniteRealQ[value], N[value], $Failed]
];

(* Central finite differences of the marginal objective.  This is used for
   fixed-effect covariance; the conditional Gauss--Newton information is not
   a valid substitute for marginal-likelihood curvature. *)
nleFiniteDifferenceHessian[objective_, point_List, relativeStep_: 10.^-4] := Module[
  {x = N[point], p = Length[point], steps, center, hessian, ei, ej,
   fpp, fpm, fmp, fmm, fp, fm},
  If[!nleRealVectorQ[x] || !nleFiniteRealQ[relativeStep] || relativeStep <= 0.,
    Return[Failure["InvalidFiniteDifferenceSpecification", <||>]]];
  steps = relativeStep*(1. + Abs[x]); center = nleObjectiveValue[objective, x];
  If[center === $Failed, Return[Failure["MarginalObjectiveEvaluationFailure", <||>]]];
  hessian = ConstantArray[0., {p, p}];
  Do[
    ei = UnitVector[p, i] steps[[i]];
    fp = nleObjectiveValue[objective, x + ei];
    fm = nleObjectiveValue[objective, x - ei];
    If[MemberQ[{fp, fm}, $Failed], Return[Failure["MarginalObjectiveEvaluationFailure", <||>]]];
    hessian[[i, i]] = (fp - 2. center + fm)/steps[[i]]^2;
    Do[
      ej = UnitVector[p, j] steps[[j]];
      {fpp, fpm, fmp, fmm} = nleObjectiveValue[objective, #] & /@
        {x + ei + ej, x + ei - ej, x - ei + ej, x - ei - ej};
      If[MemberQ[{fpp, fpm, fmp, fmm}, $Failed],
        Return[Failure["MarginalObjectiveEvaluationFailure", <||>]]];
      hessian[[i, j]] = hessian[[j, i]] =
        (fpp - fpm - fmp + fmm)/(4. steps[[i]] steps[[j]]),
      {j, i + 1, p}],
    {i, p}];
  N[(hessian + Transpose[hessian])/2.]
];

nleFixedCovariance[objective_, beta_List, relativeStep_: 10.^-4] := Module[
  {hessian = nleFiniteDifferenceHessian[objective, beta, relativeStep], chol, covariance},
  If[FailureQ[hessian], Return[hessian]];
  chol = Quiet[Check[CholeskyDecomposition[hessian], $Failed]];
  If[chol === $Failed, Return[Failure["NonPositiveDefiniteMarginalInformation",
    <|"MarginalHessian" -> hessian|>]]];
  covariance = Quiet[Check[LinearSolve[hessian, IdentityMatrix[Length[beta]]], $Failed]];
  If[covariance === $Failed, Failure["MarginalInformationSolveFailure", <||>],
    <|"FixedEffectCovariance" -> N[(covariance + Transpose[covariance])/2.],
      "MarginalHessian" -> hessian, "FiniteDifferenceRelativeStep" -> relativeStep|>]
];

End[];
EndPackage[];

(* ::Package:: *)

(*
  GaussianEngine.wl -- package-private Gaussian mixed-model primitives.

  This module deliberately contains no public API and no optimizer.  It is a
  collection of deterministic transformations/evaluators for the public fit
  layer.  The design follows two well-tested reference implementations:

    * lme4 represents b = Lambda.u, u ~ N(0,I), and solves a sparse
      penalized least-squares problem (see lme4/src/predModule.cpp).
    * nlme first applies within-group correlation and variance-function
      factors (see nlme/R/corStruct.R and nlme/R/varFunc.R).

  Important assumptions:
    * residual correlation is independent between the supplied residual
      groups; only those (usually small) blocks are factored;
    * observation weights are inverse-variance weights;
    * variance functions below return relative residual standard deviations,
      matching nlme's reciprocal varWeights convention;
    * theta uses an internal row-major lower-triangle order: diagonal entries
      of Lambda have lower bound zero, off-diagonal entries are unconstrained,
      and Lambda is relative to the residual scale supplied in the residual
      blocks.  This storage order is not a public lme4-theta interchange format;
    * the objective never constructs the dense n-by-n marginal covariance V.
      It uses R block whitening and the determinant/Woodbury identities.  A
      q-by-q penalized normal matrix is currently factored, where q is the
      number of spherical random effects.  Lambda is relative; the residual
      scale recorded by gaussianResidualBlocks converts it to the absolute
      random-effect factor used in the calculation.  Residual-correlation
      blocks themselves are dense; a single large residual group therefore
      has the corresponding dense block cost even though global V is absent.
*)

BeginPackage["MMAMixedEffects`"];
Begin["`Private`"];

ClearAll[
  gaussianPreprocessData, gaussianSparseRandomDesign,
  gaussianLambdaFromTheta, gaussianVarianceScale,
  gaussianResidualCorrelationMatrix, gaussianResidualBlocks,
  gaussianWhitenedObjective, gaussianBlockWhiten,
  geFiniteRealQ, geMissingQ, geSetting, geResolveRowValues,
  geCorrelationType, geParameter, gePairwiseDistances,
  geARMAAutocorrelation, geSafeCholesky, geLogDetFromCholesky,
  geNumericalRank, geConditionEstimate,
  geFastFiniteRealArrayQ, geRealMatrixQ, geRealVectorQ
];

geFiniteRealQ[x_] := Quiet[TrueQ[NumericQ[N[x]] && Im[N[x]] == 0 &&
    Abs[N[x]] < Infinity]];

(* Array-level validation.  A packed machine-real array cannot hold a
   symbolic, complex, or non-numeric entry, so one packing attempt replaces an
   element-by-element predicate (which dominated the cost of every objective
   evaluation).  Anything that does not pack falls back to the elementwise
   test below, so the set of accepted arrays is unchanged. *)
geFastFiniteRealArrayQ[a_] := Module[{values, packed},
  values = Which[
    Head[a] === SparseArray, Flatten[{a["NonzeroValues"], a["Background"]}],
    ListQ[a], a,
    True, Return[False]];
  If[values === {}, Return[True]];
  packed = Quiet[Developer`ToPackedArray[N[values]]];
  Developer`PackedArrayQ[packed, Real] &&
    TrueQ[Total[Abs[packed], Infinity] < Infinity]
];
geRealMatrixQ[m_] := MatrixQ[m] &&
  (geFastFiniteRealArrayQ[m] || MatrixQ[m, geFiniteRealQ]);
geRealVectorQ[v_] := VectorQ[v] &&
  (geFastFiniteRealArrayQ[v] || VectorQ[v, geFiniteRealQ]);

geMissingQ[x_] := MatchQ[x, _Missing] || x === Indeterminate ||
  x === ComplexInfinity || x === DirectedInfinity[] ||
  (NumericQ[x] && !geFiniteRealQ[x]);

(* Settings use string keys so this private module does not pre-empt the
   eventual public option symbols.  Symbol keys with the same final name are
   accepted by geSetting for straightforward public-layer integration. *)
geSetting[settings_Association, name_String, default_] := Module[{keys, hit},
  keys = Keys[settings];
  hit = SelectFirst[keys,
    Function[key, Which[StringQ[key], key, Head[key] === Symbol,
      Last[StringSplit[SymbolName[key], "`"]], True, ""] === name],
    Missing["NotFound"]];
  If[MissingQ[hit], default, settings[hit]]
];
geSetting[_, _, default_] := default;

geResolveRowValues[spec_, rows_List, rules_List, default_] := Module[{n = Length[rows], values},
  values = Which[
    spec === Automatic || spec === None, ConstantArray[default, n],
    geFiniteRealQ[spec], ConstantArray[N[spec], n],
    VectorQ[spec, (geFiniteRealQ[#] || geMissingQ[#]) &] && Length[spec] == n, spec,
    Head[spec] === Function,
      Quiet[Check[MapThread[spec[#1, Association[#2]] &, {rows, rules}], $Failed]],
    True, Quiet[Check[N[spec /. #] & /@ rules, $Failed]]
  ];
  If[values === $Failed || !ListQ[values] || Length[values] =!= n, $Failed, values]
];

(* gaussianPreprocessData[data, variables, settings]
   expects columns variables followed by response.  Missing response, weight,
   or offset values are never imputed.  "MeanImpute" applies only to numeric
   predictor columns; categorical/grouping Missing values remain invalid. *)
gaussianPreprocessData[data_, variables_List, settings_: <||>] := Module[
  {rows = Normal[data], method, n, expected, rules, weights, offsets,
   response, predictorMissing, invalid, kept, dropped, imputed = {}, means,
   cleaned, cleanedRules, cleanedWeights, cleanedOffsets, cleanedResponse,
   imputationFailed = False},
  If[!ListQ[rows] || rows === {} || !AllTrue[rows, ListQ] ||
      !SameQ @@ (Length /@ rows), Return[$Failed]];
  expected = Length[variables] + 1;
  If[Length[First[rows]] =!= expected, Return[$Failed]];
  n = Length[rows];
  method = geSetting[settings, "MissingDataMethod", "Exclude"];
  rules = Thread[variables -> #[[;; -2]]] & /@ rows;
  weights = geResolveRowValues[geSetting[settings, "Weights", Automatic], rows, rules, 1.];
  offsets = geResolveRowValues[geSetting[settings, "LinearOffsetFunction", 0.], rows, rules, 0.];
  If[weights === $Failed || offsets === $Failed, Return[$Failed]];
  response = rows[[All, -1]];
  predictorMissing = Map[geMissingQ, rows[[All, ;; -2]], {2}];
  invalid = MapThread[
    Function[{pm, yy, ww, oo}, Or @@ pm || geMissingQ[yy] || geMissingQ[ww] ||
      geMissingQ[oo] || !geFiniteRealQ[yy] || !geFiniteRealQ[ww] ||
      !geFiniteRealQ[oo] || N[ww] <= 0.],
    {predictorMissing, response, weights, offsets}];
  Which[
    MemberQ[{"Fail", "Error", None}, method] && Or @@ invalid, Return[$Failed],
    MemberQ[{"MeanImpute", "Mean"}, method],
      (* Response/weight/offset failures still force row deletion. *)
      invalid = MapThread[
        Function[{yy, ww, oo}, geMissingQ[yy] || geMissingQ[ww] || geMissingQ[oo] ||
          !geFiniteRealQ[yy] || !geFiniteRealQ[ww] || !geFiniteRealQ[oo] || N[ww] <= 0.],
        {response, weights, offsets}];
      kept = Flatten@Position[Not /@ invalid, True];
      If[kept === {}, Return[$Failed]];
      cleaned = rows[[kept]];
      means = Table[
        With[{observed = Select[cleaned[[All, j]], geFiniteRealQ]},
          If[observed === {}, Missing["NotNumeric"], Mean[N[observed]]]],
        {j, Length[variables]}];
      Do[
        If[geMissingQ[cleaned[[i, j]]],
          If[MissingQ[means[[j]]], imputationFailed = True; Break[]];
          cleaned[[i, j]] = means[[j]]; AppendTo[imputed, {kept[[i]], j}]],
        {i, Length[cleaned]}, {j, Length[variables]}];
      If[imputationFailed, Return[$Failed]];
      dropped = Complement[Range[n], kept],
    MemberQ[{"Exclude", "Drop", "ListwiseDeletion", Automatic}, method],
      kept = Flatten@Position[Not /@ invalid, True];
      If[kept === {}, Return[$Failed]];
      dropped = Complement[Range[n], kept]; cleaned = rows[[kept]],
    True, Return[$Failed]
  ];
  cleanedRules = Thread[variables -> #[[;; -2]]] & /@ cleaned;
  cleanedWeights = N[weights[[kept]]]; cleanedOffsets = N[offsets[[kept]]];
  cleanedResponse = N[cleaned[[All, -1]]];
  <|
    "Rows" -> cleaned, "Rules" -> cleanedRules,
    "Predictors" -> cleaned[[All, ;; -2]],
    "Response" -> cleanedResponse,
    "AdjustedResponse" -> (cleanedResponse - cleanedOffsets),
    "Weights" -> cleanedWeights, "SqrtWeights" -> Sqrt[cleanedWeights],
    "Offsets" -> cleanedOffsets, "KeptRowIndices" -> kept,
    "DroppedRowIndices" -> dropped, "ImputedPositions" -> imputed,
    "MissingDataMethod" -> method
  |>
];

(* A row has nonzeros only in the q columns belonging to its group. *)
gaussianSparseRandomDesign[r_?MatrixQ, groups_List] := Module[
  {n = Length[r], q, levels, index, rules},
  If[n == 0 || Length[groups] =!= n || !geRealMatrixQ[r], Return[$Failed]];
  q = Length[First[r]]; levels = DeleteDuplicates[groups];
  index = (First@FirstPosition[levels, #]) & /@ groups;
  rules = Flatten@Table[
    Table[{i, (index[[i]] - 1) q + j} -> N[r[[i, j]]], {j, q}], {i, n}];
  rules = Select[rules, Last[#] != 0. &];
  <|"DesignMatrix" -> SparseArray[rules, {n, Length[levels] q}],
    "GroupLevels" -> levels, "GroupIndex" -> index,
    "GroupCount" -> Length[levels], "TermsPerGroup" -> q|>
];

gaussianSparseRandomDesign[r_?MatrixQ, groupIndex_List, groupCount_Integer] := Module[
  {n = Length[r], q, rules},
  If[n == 0 || Length[groupIndex] =!= n || !geRealMatrixQ[r] ||
      !VectorQ[groupIndex, IntegerQ] || Min[groupIndex] < 1 || Max[groupIndex] > groupCount,
    Return[$Failed]];
  q = Length[First[r]];
  rules = Flatten@Table[
    Table[{i, (groupIndex[[i]] - 1) q + j} -> N[r[[i, j]]], {j, q}], {i, n}];
  rules = Select[rules, Last[#] != 0. &];
  SparseArray[rules, {n, groupCount q}]
];

(* Internal row-major lower triangle.  Zero diagonal values are valid
   boundary estimates; negative diagonal proposals are rejected, not folded. *)
gaussianLambdaFromTheta[theta_List, q_Integer?Positive] := Module[{lambda, k = 1},
  If[Length[theta] =!= q (q + 1)/2 || !geRealVectorQ[theta], Return[$Failed]];
  If[AnyTrue[Table[theta[[i (i + 1)/2]], {i, q}], Negative], Return[$Failed]];
  lambda = ConstantArray[0., {q, q}];
  Do[
    lambda[[i, j]] = N[theta[[k]]]; k++, {i, q}, {j, i}];
  SparseArray[lambda]
];

gaussianLambdaFromTheta[theta_List, q_Integer?Positive, groupCount_Integer?Positive] := Module[{one},
  one = gaussianLambdaFromTheta[theta, q];
  If[one === $Failed, $Failed, KroneckerProduct[SparseArray[IdentityMatrix[groupCount]], one]]
];

(* Relative residual standard deviations.  Forms mirror nlme varIdent,
   varPower, varExp, and varConstPower.  Products compose multiplicatively. *)
gaussianVarianceScale[spec_, covariate_List, strata_: Automatic] := Module[
  {n = Length[covariate], type, pars, power, constant, ratios, values, factors},
  type = Which[
    spec === None || spec === Automatic || spec === "Identity", "Identity",
    AssociationQ[spec], ToString[Lookup[spec, "Type", "Identity"]],
    ListQ[spec] && spec =!= {}, ToString[First[spec]], True, Return[$Failed]];
  pars = If[AssociationQ[spec], spec, <||>];
  values = Switch[type,
    "Identity", ConstantArray[1., n],
    "ByLevel",
      If[strata === Automatic || Length[strata] =!= n, Return[$Failed]];
      ratios = Lookup[pars, "Ratios", If[Length[spec] >= 2, spec[[2]], <||>]];
      If[!AssociationQ[ratios], Return[$Failed]];
      N[Lookup[ratios, #, 1.]] & /@ strata,
    "Power",
      power = N[Lookup[pars, "Power", If[Length[spec] >= 2, spec[[2]], 0.]]];
      Max[Abs[N[#]], 10.^-12]^power & /@ covariate,
    "Exponential",
      power = N[Lookup[pars, "Power", Lookup[pars, "Exponent", If[Length[spec] >= 2, spec[[2]], 0.]]]];
      Exp[power N[#]] & /@ covariate,
    "ConstantPower",
      constant = N[Lookup[pars, "Constant", If[Length[spec] >= 2, spec[[2]], .1]]];
      power = N[Lookup[pars, "Power", If[Length[spec] >= 3, spec[[3]], 0.]]];
      constant + Abs[N[#]]^power & /@ covariate,
    "Product" | "Products",
      factors = Lookup[pars, "Factors", If[ListQ[spec], Rest[spec], {}]];
      If[!ListQ[factors] || factors === {}, Return[$Failed]];
      Times @@ (gaussianVarianceScale[#, covariate, strata] & /@ factors),
    _, Return[$Failed]
  ];
  If[!geRealVectorQ[values] || Length[values] =!= n || Min[values] <= 0.,
    $Failed, N[values]]
];

geCorrelationType[spec_] := Which[
  spec === None || spec === Automatic || spec === "None", "None",
  StringQ[spec], spec,
  AssociationQ[spec], ToString[Lookup[spec, "Type", "None"]],
  ListQ[spec] && spec =!= {}, ToString[First[spec]], True, "Invalid"
];

geParameter[spec_, key_String, default_] := Which[
  AssociationQ[spec], Lookup[spec, key, default],
  ListQ[spec] && Length[spec] >= 2 && key === "Phi", spec[[2]],
  True, default
];

gePairwiseDistances[coordinates_] := Module[{coords = N[coordinates]},
  If[geRealVectorQ[coords], coords = List /@ coords];
  If[!geRealMatrixQ[coords], Return[$Failed]];
  Table[EuclideanDistance[coords[[i]], coords[[j]]], {i, Length[coords]}, {j, Length[coords]}]
];

(* Innovations/psi representation of a causal ARMA process.  The finite tail
   is extended until at least 250 lags past the requested maximum. *)
geARMAAutocorrelation[ar_List, ma_List, maxLag_Integer?NonNegative] := Module[
  {p = Length[ar], q = Length[ma], tail, psi, gamma, value},
  If[!VectorQ[Join[ar, ma], geFiniteRealQ], Return[$Failed]];
  tail = Max[300, maxLag + 250, 20 (p + q + 1)];
  psi = ConstantArray[0., tail + maxLag + 1]; psi[[1]] = 1.;
  Do[
    value = If[k <= q, N[ma[[k]]], 0.] +
      Sum[If[k - i >= 0, N[ar[[i]]] psi[[k - i + 1]], 0.], {i, p}];
    psi[[k + 1]] = value,
    {k, 1, Length[psi] - 1}];
  If[Max[Abs[Take[psi, -20]]] > 10.^-7, Return[$Failed]];
  gamma = Table[Sum[psi[[j + 1]] psi[[j + lag + 1]],
      {j, 0, Length[psi] - lag - 1}], {lag, 0, maxLag}];
  If[gamma[[1]] <= 0., $Failed, N[gamma/gamma[[1]]]]
];

gaussianResidualCorrelationMatrix[spec_, covariate_] := Module[
  {type = geCorrelationType[spec], m = Length[covariate], phi, range, nugget,
   distances, corr, ar, ma, acf, maxLag, lags, matrix, lower},
  If[m == 0, Return[$Failed]];
  corr = Switch[type,
    "None", IdentityMatrix[m],
    "AR1",
      phi = N[geParameter[spec, "Phi", 0.]];
      If[!geFiniteRealQ[phi] || Abs[phi] >= 1., Return[$Failed]];
      lags = If[covariate === Automatic, Range[m], N[covariate]];
      If[!geRealVectorQ[lags], Return[$Failed]];
      matrix = Outer[Subtract, lags, lags];
      If[Max[Abs[Flatten[matrix - Round[matrix]]]] >= 10^-10, Return[$Failed]];
      matrix = Abs[Round[matrix]];
      (* 0.^0 is Indeterminate, so the uncorrelated case is written directly. *)
      If[phi == 0., N[1 - Unitize[matrix]], phi^matrix],
    "ContinuousAR1",
      phi = N[geParameter[spec, "Phi", .2]];
      If[!geFiniteRealQ[phi] || phi <= 0. || phi >= 1. ||
          !geRealVectorQ[covariate], Return[$Failed]];
      Outer[phi^Abs[#1 - #2] &, N[covariate], N[covariate]],
    "CompoundSymmetry",
      phi = N[geParameter[spec, "Rho", geParameter[spec, "Phi", 0.]]];
      If[!geFiniteRealQ[phi] || phi >= 1. || phi <= -1./Max[1, m - 1], Return[$Failed]];
      ConstantArray[phi, {m, m}] + (1. - phi) IdentityMatrix[m],
    "ARMA",
      ar = N[If[AssociationQ[spec], Lookup[spec, "AR", {}], If[Length[spec] >= 2, spec[[2]], {}]]];
      ma = N[If[AssociationQ[spec], Lookup[spec, "MA", {}], If[Length[spec] >= 3, spec[[3]], {}]]];
      lags = If[covariate === Automatic, Range[m], N[covariate]];
      If[!geRealVectorQ[lags], Return[$Failed]];
      matrix = Abs[Outer[Subtract, lags, lags]];
      If[Max[Abs[Flatten[matrix - Round[matrix]]]] > 10^-10, Return[$Failed]];
      maxLag = Max[Round[Flatten[matrix]]]; acf = geARMAAutocorrelation[ar, ma, maxLag];
      If[acf === $Failed, Return[$Failed]]; Map[acf[[Round[#] + 1]] &, matrix, {2}],
    "Exponential" | "Gaussian" | "Spherical",
      range = N[geParameter[spec, "Range", 1.]];
      nugget = N[geParameter[spec, "Nugget", 0.]];
      If[!geFiniteRealQ[range] || range <= 0. || !geFiniteRealQ[nugget] ||
          nugget < 0. || nugget >= 1., Return[$Failed]];
      distances = gePairwiseDistances[covariate]; If[distances === $Failed, Return[$Failed]];
      matrix = Switch[type,
        "Exponential", Exp[-distances/range],
        "Gaussian", Exp[-(distances/range)^2],
        "Spherical", Map[Function[d, If[d >= range, 0.,
          1. - 1.5 d/range + .5 (d/range)^3]], distances, {2}]];
      (1. - nugget) matrix + nugget IdentityMatrix[m],
    "Unstructured",
      matrix = If[AssociationQ[spec], Lookup[spec, "Matrix", Missing["Absent"]],
        If[Length[spec] >= 2, spec[[2]], Missing["Absent"]]];
      If[geRealMatrixQ[matrix] && Dimensions[matrix] === {m, m}, N[matrix],
        lower = If[AssociationQ[spec], Lookup[spec, "LowerFactor", Missing["Absent"]], Missing["Absent"]];
        If[!geRealMatrixQ[lower] || Dimensions[lower] =!= {m, m}, Return[$Failed]];
        matrix = N[lower].Transpose[N[lower]];
        matrix/Sqrt[Outer[Times, Diagonal[matrix], Diagonal[matrix]]]
      ],
    _, Return[$Failed]
  ];
  If[!geRealMatrixQ[corr] || Max[Abs[Diagonal[N[corr]] - 1.]] > 10^-8 ||
      Max[Abs[N[corr] - Transpose[N[corr]]]] > 10^-8 ||
      geSafeCholesky[N[corr]] === $Failed, $Failed, N[corr]]
];

(* Products such as Transpose[X].P.X are mathematically symmetric, but dense
   floating-point evaluation can leave antisymmetric roundoff at roughly
   machine epsilon.  CholeskyDecomposition intentionally rejects a matrix
   that is not represented as Hermitian, even when its symmetric part is
   safely positive definite.  Symmetrizing here removes that representation
   artefact without changing the model covariance or its likelihood to
   working precision. *)
geSafeCholesky[m_?MatrixQ] := Module[
  {numeric = N[m], symmetric, asymmetry, scale},
  If[Dimensions[numeric][[1]] =!= Dimensions[numeric][[2]], Return[$Failed]];
  asymmetry = Max[Abs[Flatten[numeric - ConjugateTranspose[numeric]]]];
  scale = Max[1., Max[Abs[Flatten[numeric]]]];
  If[!geFiniteRealQ[asymmetry] || asymmetry > 10.^-10 scale,
    Return[$Failed]];
  symmetric = (numeric + ConjugateTranspose[numeric])/2.;
  Quiet[Check[CholeskyDecomposition[symmetric], $Failed]]
];
geLogDetFromCholesky[ch_?MatrixQ] := 2. Total[Log[Abs[Diagonal[ch]]]];

(* gaussianResidualBlocks returns covariance matrices and factors per group.
   scales are relative SDs; weights are inverse variances. *)
gaussianResidualBlocks[spec_, groups_List, covariate_, sigma_?geFiniteRealQ,
    scales_List, weights_List] := Module[
  {n = Length[groups], index, levels, rowsBy, cov, blocks, idx, corr, sd, matrix, chol,
   tag, diagonalQ, allSD = None},
  If[sigma <= 0. || Length[scales] =!= n || Length[weights] =!= n ||
      !geRealVectorQ[scales] || Min[scales] <= 0. ||
      !geRealVectorQ[weights] || Min[weights] <= 0., Return[$Failed]];
  cov = If[covariate === Automatic, Automatic, covariate];
  If[cov =!= Automatic && Length[cov] =!= n, Return[$Failed]];
  (* PositionIndex keeps levels in order of first appearance, as
     DeleteDuplicates did, but in one pass. *)
  index = PositionIndex[groups]; levels = Keys[index]; rowsBy = Values[index];
  diagonalQ = geCorrelationType[spec] === "None";
  If[diagonalQ,
    (* Independent residuals: R is diagonal.  Every block factor is stored as
       a sparse diagonal matrix and whitening is an elementwise division, so
       the cost is linear in the number of observations. *)
    allSD = Quiet[N[sigma scales/Sqrt[weights]]];
    (* The dense path rejects, through its Cholesky factorization, a residual
       covariance that is not a positive machine number.  Keep that contract:
       standard deviations, variances, and reciprocals must all be finite
       positive machine reals. *)
    If[!geFastFiniteRealArrayQ[allSD] || !TrueQ[Min[allSD] > 0.] ||
        !geFastFiniteRealArrayQ[Quiet[allSD^2]] ||
        !TrueQ[Min[Quiet[allSD^2]] > 0.] ||
        !geFastFiniteRealArrayQ[Quiet[1./allSD]], Return[$Failed]];
    blocks = Table[
      idx = rowsBy[[k]]; sd = allSD[[idx]];
      <|"GroupLevel" -> levels[[k]], "Rows" -> idx,
        "CorrelationMatrix" -> IdentityMatrix[Length[idx], SparseArray],
        "CovarianceMatrix" -> DiagonalMatrix[SparseArray[sd^2]],
        "CholeskyFactor" -> DiagonalMatrix[SparseArray[sd]],
        "LogDeterminant" -> 2. Total[Log[sd]]|>,
      {k, Length[levels]}],
    blocks = Catch[Table[
      idx = rowsBy[[k]];
      corr = gaussianResidualCorrelationMatrix[spec,
        If[cov === Automatic, Range[Length[idx]], cov[[idx]]]];
      If[corr === $Failed, Throw[$Failed, tag]];
      sd = N[sigma scales[[idx]]/Sqrt[weights[[idx]]]];
      matrix = DiagonalMatrix[sd].corr.DiagonalMatrix[sd];
      chol = geSafeCholesky[matrix]; If[chol === $Failed, Throw[$Failed, tag]];
      <|"GroupLevel" -> levels[[k]], "Rows" -> idx,
        "CorrelationMatrix" -> corr, "CovarianceMatrix" -> matrix,
        "CholeskyFactor" -> chol, "LogDeterminant" -> geLogDetFromCholesky[chol]|>,
      {k, Length[levels]}], tag]];
  If[blocks === $Failed, Return[$Failed]];
  <|"Blocks" -> blocks, "GroupLevels" -> levels,
    "LogDeterminant" -> Total[Lookup[blocks, "LogDeterminant"]],
    "ObservationCount" -> n, "ResidualScale" -> N[sigma],
    "DiagonalStandardDeviations" -> allSD,
    "ResidualBlockSizes" -> (Length /@ rowsBy),
    "LargestResidualBlockSize" -> Max[Length /@ rowsBy],
    "DenseResidualBlockWarning" -> Max[Length /@ rowsBy] > 256|>
];

(* CholeskyDecomposition returns U with covariance = Transpose[U].U.
   Hence solving Transpose[U].x = a applies the left whitening factor. *)
gaussianBlockWhiten[a_SparseArray, residualBlocks_Association] := Module[
  {blocks = Lookup[residualBlocks, "Blocks", {}], rules = {}, idx, solved,
   failed = False, order, pieces},
  If[blocks === {} || Length[a] =!= Lookup[residualBlocks, "ObservationCount", -1],
    Return[$Failed]];
  If[ListQ[Lookup[residualBlocks, "DiagonalStandardDeviations", None]],
    Return[DiagonalMatrix[SparseArray[
      1./residualBlocks["DiagonalStandardDeviations"]]].a]];
  (* When the blocks partition the rows, whiten block by block, stack the
     sparse pieces, and undo the row permutation.  This avoids rebuilding the
     result from pattern-matched array rules. *)
  order = Join @@ Lookup[blocks, "Rows"];
  If[Length[Dimensions[a]] == 2 && Sort[order] === Range[Length[a]],
    pieces = Table[
      If[failed, Null,
        solved = Quiet[Check[LinearSolve[Transpose[block["CholeskyFactor"]],
          Normal[a[[block["Rows"]]]]], $Failed]];
        If[solved === $Failed, failed = True; Null, SparseArray[solved]]],
      {block, blocks}];
    If[failed, Return[$Failed]];
    Return[SparseArray[(Join @@ pieces)[[InversePermutation[order]]]]]];
  Do[
    idx = block["Rows"];
    solved = Quiet[Check[LinearSolve[Transpose[block["CholeskyFactor"]],
      Normal[a[[idx]]]], $Failed]];
    If[solved === $Failed, failed = True; Break[]];
    rules = Join[rules, Cases[ArrayRules[SparseArray[solved]],
      ({i_Integer, j_Integer} -> value_) :> ({idx[[i]], j} -> value)]],
    {block, blocks}];
  If[failed, Return[$Failed]];
  SparseArray[rules, Dimensions[a]]
];

gaussianBlockWhiten[a_, residualBlocks_Association] := Module[
  {blocks = Lookup[residualBlocks, "Blocks", {}], result, idx, solved,
   failed = False},
  If[blocks === {} || Length[a] =!= Lookup[residualBlocks, "ObservationCount", -1],
    Return[$Failed]];
  If[ListQ[Lookup[residualBlocks, "DiagonalStandardDeviations", None]],
    Return[N[a]/residualBlocks["DiagonalStandardDeviations"]]];
  result = ConstantArray[0., Dimensions[a]];
  Do[
    idx = block["Rows"];
    solved = Quiet[Check[LinearSolve[Transpose[block["CholeskyFactor"]], N[a[[idx]]]], $Failed]];
    If[solved === $Failed, failed = True; Break[]]; result[[idx]] = solved,
    {block, blocks}];
  If[failed, Return[$Failed]];
  result
];

(* All singular values are requested, so a sparse argument is converted
   explicitly; this is what SingularValueList does anyway, without the
   SingularValueList::arh notice reaching the user. *)
geNumericalRank[m_?MatrixQ] := Module[{s = SingularValueList[N[Normal[m]]], tol},
  If[s === {}, 0, tol = Max[Dimensions[m]] Max[s] 10.^-12; Count[s, x_ /; x > tol]]
];
geConditionEstimate[m_?MatrixQ] := Module[{s = SingularValueList[N[Normal[m]]], positive},
  positive = Select[s, # > Max[Dimensions[m]] Max[s] 10.^-14 &];
  If[positive === {}, Infinity, Max[positive]/Min[positive]]
];

(* Exact profiled Gaussian ML/REML evaluation for fixed covariance parameters.
   z has dimensions n-by-r and lambda r-by-q.  The function returns both
   spherical modes u and conditional random effects b = lambda.u. *)
gaussianWhitenedObjective[x_?MatrixQ, y_List, z_, lambda_,
    residualBlocks_Association, remlQ_: True, computeDiagnostics_: True] := Module[
  {n = Length[y], p, xw, yw, zw, w, q, lambdaAbsolute, residualScale,
   k, kchol, project, px, py,
   info, ichol, beta, covBeta, marginalResidual, whitenedMarginal,
   u, b, conditionalResidual, quadratic, logDetR, logDetK, logDetX = 0.,
   logDetV, nll, rankX, rankLambda, diagnostics},
  If[n == 0 || Length[x] =!= n || Length[z] =!= n || !geRealVectorQ[y] ||
      !geRealMatrixQ[x] || !geRealMatrixQ[z] ||
      !geRealMatrixQ[Normal[lambda]], Return[$Failed]];
  p = Length[First[x]];
  If[Dimensions[z][[2]] =!= Dimensions[lambda][[1]], Return[$Failed]];
  xw = gaussianBlockWhiten[N[x], residualBlocks];
  yw = gaussianBlockWhiten[N[y], residualBlocks];
  zw = gaussianBlockWhiten[z, residualBlocks];
  If[MemberQ[{xw, yw, zw}, $Failed], Return[$Failed]];
  residualScale = Lookup[residualBlocks, "ResidualScale", 1.];
  If[!geFiniteRealQ[residualScale] || residualScale <= 0., Return[$Failed]];
  lambdaAbsolute = residualScale lambda;
  w = N[zw.lambdaAbsolute]; q = Dimensions[w][[2]];
  If[q == 0,
    k = ConstantArray[0., {0, 0}]; kchol = {}; logDetK = 0.;
    project[a_] := a,
    k = SparseArray[Band[{1, 1}] -> 1., {q, q}] + Transpose[w].w;
    kchol = geSafeCholesky[k]; If[kchol === $Failed, Return[$Failed]];
    logDetK = geLogDetFromCholesky[kchol];
    project[a_] := a - w.LinearSolve[k, Transpose[w].a]
  ];
  px = project[xw]; py = project[yw]; info = Transpose[xw].px;
  rankX = geNumericalRank[info]; If[rankX < p, Return[$Failed]];
  ichol = geSafeCholesky[info]; If[ichol === $Failed, Return[$Failed]];
  beta = LinearSolve[info, Transpose[xw].py]; covBeta = LinearSolve[info, IdentityMatrix[p]];
  marginalResidual = N[y - x.beta]; whitenedMarginal = yw - xw.beta;
  If[q == 0, u = {}; b = {},
    u = LinearSolve[k, Transpose[w].whitenedMarginal]; b = lambdaAbsolute.u];
  conditionalResidual = If[q == 0, marginalResidual, N[marginalResidual - z.b]];
  quadratic = whitenedMarginal.project[whitenedMarginal];
  logDetR = residualBlocks["LogDeterminant"]; logDetV = logDetR + logDetK;
  If[TrueQ[remlQ], logDetX = geLogDetFromCholesky[ichol];
    nll = .5 ((n - p) Log[2. Pi] + logDetV + logDetX + quadratic),
    nll = .5 (n Log[2. Pi] + logDetV + quadratic)];
  If[!geFiniteRealQ[nll], Return[$Failed]];
  diagnostics = If[TrueQ[computeDiagnostics],
    rankLambda = If[q == 0, 0, geNumericalRank[lambdaAbsolute]];
    <|"EvaluationSucceeded" -> True, "FactorizationSucceeded" -> True,
      "ObservationCount" -> n, "FixedEffectCount" -> p,
      "SphericalRandomEffectCount" -> q, "FixedDesignRank" -> rankX,
      "LambdaRank" -> rankLambda, "BoundaryDimension" -> (q - rankLambda),
      "ResidualBlockSizes" -> Lookup[residualBlocks, "ResidualBlockSizes", {}],
      "LargestResidualBlockSize" -> Lookup[residualBlocks,
        "LargestResidualBlockSize", n],
      "DenseResidualBlockWarning" -> TrueQ@Lookup[residualBlocks,
        "DenseResidualBlockWarning", False],
      "FixedInformationConditionNumber" -> geConditionEstimate[info],
      "PenalizedConditionNumber" -> If[q == 0, 1., geConditionEstimate[k]],
      "GlobalObservationCovarianceConstructed" -> False|>,
    <|"DiagnosticsDeferred" -> True,
      "GlobalObservationCovarianceConstructed" -> False|>];
  <|
    "NegativeLogLikelihood" -> N[nll], "LogLikelihood" -> N[-nll],
    "Method" -> If[TrueQ[remlQ], "REML", "ML"],
    "Beta" -> N[beta], "FixedEffectCovariance" -> N[covBeta],
    "CovarianceMatrix" -> N[covBeta], "RandomEffectFactor" -> lambdaAbsolute,
    "FixedInformation" -> N[info], "LogDetResidualCovariance" -> N[logDetR],
    "LogDetPenalizedMatrix" -> N[logDetK], "LogDetMarginalCovariance" -> N[logDetV],
    "LogDetFixedInformation" -> N[logDetX], "QuadraticForm" -> N[quadratic],
    "MarginalResiduals" -> marginalResidual,
    "ConditionalResiduals" -> conditionalResidual,
    "WhitenedMarginalResiduals" -> N[whitenedMarginal],
    "SphericalConditionalModes" -> Normal[N[u]], "ConditionalModes" -> Normal[N[b]],
    "PenalizedMatrix" -> N[k], "Diagnostics" -> diagnostics
  |>
];

End[];
EndPackage[];

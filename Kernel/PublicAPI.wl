(* ::Package:: *)

(*
  PublicAPI.wl

  Wolfram-style user-facing interface for the independently testable Gaussian,
  generalized, nonlinear, and small-sample-inference engines. The exported
  symbols are ordinary local Wolfram Language functions; no web service or
  network API is involved.
*)

(* A pure function, so that no helper symbol is created in the context that
   loads this file. *)
Function[
  If[!NameQ["MMAMixedEffects`Private`gaussianWhitenedObjective"],
    Get[FileNameJoin[{#, "GaussianEngine.wl"}]]];
  If[!NameQ["MMAMixedEffects`Private`geConditionalMode"],
    Get[FileNameJoin[{#, "GeneralizedEngine.wl"}]]];
  If[!NameQ["MMAMixedEffects`Private`afResolveAdvancedFamily"],
    Get[FileNameJoin[{#, "AdvancedFamilies.wl"}]]];
  If[!NameQ["MMAMixedEffects`Private`nleConditionalMode"],
    Get[FileNameJoin[{#, "NonlinearEngine.wl"}]]];
  If[!NameQ["MMAMixedEffects`Private`satterthwaiteInferenceFromV"],
    Get[FileNameJoin[{#, "Inference.wl"}]]];
][DirectoryName[ExpandFileName[$InputFileName]]];

BeginPackage["MMAMixedEffects`"];

ClearAll[MixedEffectsModelFit, GeneralizedMixedEffectsModelFit,
  NonlinearMixedEffectsModelFit,
  MixedEffectsModel, NestedGrouping, ResidualCorrelation, ResidualGrouping,
  ResidualCovariate, VarianceFunction, VarianceCovariate, VarianceStrata,
  DegreesOfFreedomMethod, LikelihoodApproximation, QuadratureOrder,
  MaxQuadraturePoints, Trials, DispersionParameter, NewGroupAction,
  IncludeRandomEffects, OptimizationStarts, OptimizationMethod,
  InnerMaxIterations, ConvergenceTolerance];

ClearAll[MixedEffectsFamily, ZeroInflatedFamily, HurdleFamily];

MixedEffectsModelFit::usage =
  "MixedEffectsModelFit[data, fixed, random, vars] fits a Gaussian linear mixed-effects model. fixed is a list of Wolfram Language basis expressions. random is {terms, group} or a list of such specifications for crossed or nested effects.";
GeneralizedMixedEffectsModelFit::usage =
  "GeneralizedMixedEffectsModelFit[data, fixed, random, vars] fits a generalized linear mixed-effects model. Use ExponentialFamily and LinkFunction to specify the response model and LikelihoodApproximation to select \"Laplace\" or \"AdaptiveGaussHermite\".";
NonlinearMixedEffectsModelFit::usage =
  "NonlinearMixedEffectsModelFit[data, model, starts, random, vars] fits a Gaussian nonlinear mixed-effects model. starts gives initial rules for the nonlinear parameters; random is {parameters,group} or a list of specifications for crossed or nested effects.";
MixedEffectsModel::usage =
  "MixedEffectsModel is the fitted-model object returned by mixed-effects fitting functions. model[prop] extracts a property, model[{prop1,...}] extracts an Association, and model[x1,x2,...] predicts.";
NestedGrouping::usage =
  "NestedGrouping[g1,g2,...] is an inert grouping key for random effects nested within successively broader grouping factors.";

ResidualCorrelation::usage = "ResidualCorrelation is an option specifying a within-group residual correlation model.";
ResidualGrouping::usage = "ResidualGrouping is an option specifying the independent residual blocks used by a residual correlation model.";
ResidualCovariate::usage = "ResidualCovariate is an option specifying time or spatial coordinates for residual correlation.";
VarianceFunction::usage = "VarianceFunction is an option specifying relative residual standard deviations, including ByLevel, Power, Exponential, ConstantPower, and Product forms.";
VarianceCovariate::usage = "VarianceCovariate is an option specifying the numeric covariate used by VarianceFunction.";
VarianceStrata::usage = "VarianceStrata is an option specifying levels used by a ByLevel variance function.";
DegreesOfFreedomMethod::usage = "DegreesOfFreedomMethod is an option specifying \"Normal\", \"Satterthwaite\", or \"KenwardRoger\" fixed-effect inference.";
LikelihoodApproximation::usage = "LikelihoodApproximation is an option specifying \"Laplace\" or \"AdaptiveGaussHermite\" integration for a generalized mixed model.";
QuadratureOrder::usage = "QuadratureOrder is an option specifying the Gauss-Hermite order per independent random-effect component.";
MaxQuadraturePoints::usage = "MaxQuadraturePoints is an option placing an explicit upper bound on the quadrature grid; exceeding it returns a failure rather than silently changing approximation.";
Trials::usage = "Trials is an option specifying binomial trial counts, as a scalar, vector, function, or Wolfram Language expression.";
DispersionParameter::usage = "DispersionParameter is an option specifying a positive response dispersion or Automatic to estimate it for families with dispersion.";
NewGroupAction::usage = "NewGroupAction specifies how prediction treats an unseen grouping level: \"Population\" omits its random effect and \"Fail\" returns $Failed.";
IncludeRandomEffects::usage = "IncludeRandomEffects is a prediction option specifying whether known-group conditional modes are included.";
OptimizationStarts::usage = "OptimizationStarts is an option specifying the number of deterministic optimization starts.";
OptimizationMethod::usage = "OptimizationMethod is an option specifying the method passed to FindMinimum, or Automatic.";
InnerMaxIterations::usage = "InnerMaxIterations is an option specifying the maximum conditional-mode iterations for a generalized mixed model.";
ConvergenceTolerance::usage = "ConvergenceTolerance is an option specifying the scaled projected-gradient convergence tolerance.";
MixedEffectsFamily::usage = "MixedEffectsFamily[] lists available response families. MixedEffectsFamily[spec] returns a validated response-family Association for use with ExponentialFamily. Family parameters can be supplied in an Association.";
ZeroInflatedFamily::usage = "ZeroInflatedFamily[base,p] constructs a normalized zero-inflated count-family specification with structural-zero probability p.";
HurdleFamily::usage = "HurdleFamily[base,p] constructs a normalized hurdle count-family specification with zero probability p and a zero-truncated positive component.";

MixedEffectsModelFit::data =
  "The data must be a nonempty rectangular list with one column for each variable in `1` and a final numeric response column.";
MixedEffectsModelFit::spec = "The fixed or random specification could not be evaluated numerically for variables `1`.";
MixedEffectsModelFit::rank = "The fixed-effects design matrix is rank deficient.";
MixedEffectsModelFit::method = "Method must be \"ML\" or \"REML\", not `1`.";
MixedEffectsModelFit::optx = "Unknown option `1` for `2`.";
MixedEffectsModelFit::opt = "Numerical optimization did not produce a finite fitted model.";
MixedEffectsModelFit::infer = "The requested `1` inference could not be computed; normal-approximation entries are returned with an inference diagnostic.";

MixedEffectsModelFit::varval = "The model variable(s) at position(s) `1` of the variable list are not symbols: they already had values, which were substituted before fitting. Clear those symbols or use other names.";
MixedEffectsModelFit::vardup = "The variable list `1` contains duplicates.";
MixedEffectsModelFit::wprec = "WorkingPrecision -> `1` is not supported; the fit uses machine precision.";
MixedEffectsModelFit::args = "MixedEffectsModelFit was called with `1` argument(s) in a form that matches no definition. The expected form is MixedEffectsModelFit[data, fixed, random, vars, opts], where fixed and vars are lists and opts are option rules.";

GeneralizedMixedEffectsModelFit::varval = MixedEffectsModelFit::varval;
GeneralizedMixedEffectsModelFit::vardup = MixedEffectsModelFit::vardup;
GeneralizedMixedEffectsModelFit::wprec = MixedEffectsModelFit::wprec;
GeneralizedMixedEffectsModelFit::args = "GeneralizedMixedEffectsModelFit was called with `1` argument(s) in a form that matches no definition. The expected form is GeneralizedMixedEffectsModelFit[data, fixed, random, vars, opts], where fixed and vars are lists and opts are option rules.";
NonlinearMixedEffectsModelFit::varval = MixedEffectsModelFit::varval;
NonlinearMixedEffectsModelFit::vardup = MixedEffectsModelFit::vardup;
NonlinearMixedEffectsModelFit::wprec = MixedEffectsModelFit::wprec;
NonlinearMixedEffectsModelFit::args = "NonlinearMixedEffectsModelFit was called with `1` argument(s) in a form that matches no definition. The expected form is NonlinearMixedEffectsModelFit[data, model, starts, random, vars, opts], where starts and vars are lists and opts are option rules.";

GeneralizedMixedEffectsModelFit::data = MixedEffectsModelFit::data;
GeneralizedMixedEffectsModelFit::spec = MixedEffectsModelFit::spec;
GeneralizedMixedEffectsModelFit::rank = MixedEffectsModelFit::rank;
GeneralizedMixedEffectsModelFit::optx = MixedEffectsModelFit::optx;
GeneralizedMixedEffectsModelFit::family = "The response, family, link, trials, or dispersion specification is invalid.";
GeneralizedMixedEffectsModelFit::approx = "LikelihoodApproximation must be \"Laplace\" or \"AdaptiveGaussHermite\", not `1`.";
GeneralizedMixedEffectsModelFit::quadpts = "Adaptive Gauss-Hermite quadrature with QuadratureOrder -> `1` needs `2` points for a connected random-effects component of dimension `3`, which exceeds MaxQuadraturePoints -> `4`. Raise MaxQuadraturePoints, lower QuadratureOrder, or use LikelihoodApproximation -> \"Laplace\".";
GeneralizedMixedEffectsModelFit::opt = "Generalized mixed-model optimization did not produce a finite fitted model.";
MixedEffectsFamily::optx = MixedEffectsModelFit::optx;

NonlinearMixedEffectsModelFit::data = MixedEffectsModelFit::data;
NonlinearMixedEffectsModelFit::spec = "The nonlinear model, parameter starts, or random-effects specification is invalid for variables `1`.";
NonlinearMixedEffectsModelFit::model = "The nonlinear model or its symbolic derivatives did not evaluate numerically at the supplied starting values.";
NonlinearMixedEffectsModelFit::sym = "The nonlinear model contains unresolved symbol(s) `1`. Add each parameter to starts or each covariate to vars, or correct the symbol name.";
NonlinearMixedEffectsModelFit::nonsmooth = "The nonlinear model contains a nonsmooth construct (`1`). Derivative-based fitting requires a twice-differentiable model over the fitted parameter region; use a scientifically appropriate smooth formulation.";
NonlinearMixedEffectsModelFit::method = "Method must be \"ML\", \"Laplace\", or \"AdaptiveGaussHermite\", not `1`.";
NonlinearMixedEffectsModelFit::approx = "LikelihoodApproximation must be \"Laplace\" or \"AdaptiveGaussHermite\", not `1`.";
NonlinearMixedEffectsModelFit::optx = MixedEffectsModelFit::optx;
NonlinearMixedEffectsModelFit::quadpts = GeneralizedMixedEffectsModelFit::quadpts;
NonlinearMixedEffectsModelFit::resauto = "Nonlinear fits use fixed residual-correlation and variance-function parameters; the setting `1` contains Automatic. Supply numeric parameter values.";
NonlinearMixedEffectsModelFit::opt = "Nonlinear mixed-model optimization did not produce a finite fitted model.";

MixedEffectsModel::prop = "`1` is not an available fitted-model property.";
MixedEffectsModel::point = "The prediction arguments must supply one value for every model variable, or an Association keyed by variable symbols or names.";
MixedEffectsModel::newgroup = "Grouping level `1` was not observed during fitting.";
MixedEffectsModel::optx = "Unknown prediction option `1`.";

Options[MixedEffectsModelFit] = {
  Method -> "REML", Weights -> Automatic, LinearOffsetFunction -> None,
  MissingDataMethod -> "Exclude", ResidualCorrelation -> None,
  ResidualGrouping -> Automatic, ResidualCovariate -> Automatic,
  VarianceFunction -> "Identity", VarianceCovariate -> Automatic,
  VarianceStrata -> Automatic, DegreesOfFreedomMethod -> "Normal",
  ConfidenceLevel -> .95, MaxIterations -> 600, AccuracyGoal -> Automatic,
  PrecisionGoal -> Automatic, WorkingPrecision -> MachinePrecision,
  OptimizationMethod -> Automatic, OptimizationStarts -> 3,
  ConvergenceTolerance -> 10.^-5, ProgressReporting -> Automatic,
  EvaluationMonitor -> None, StepMonitor -> None
};

Options[GeneralizedMixedEffectsModelFit] = {
  ExponentialFamily -> Automatic, LinkFunction -> Automatic,
  Weights -> Automatic, LinearOffsetFunction -> None,
  MissingDataMethod -> "Exclude", Trials -> Automatic,
  DispersionParameter -> Automatic, LikelihoodApproximation -> "Laplace",
  QuadratureOrder -> 7, MaxQuadraturePoints -> 200000,
  MaxIterations -> 500, InnerMaxIterations -> 100,
  AccuracyGoal -> Automatic, PrecisionGoal -> Automatic,
  WorkingPrecision -> MachinePrecision, OptimizationMethod -> Automatic,
  OptimizationStarts -> 3, ConvergenceTolerance -> 10.^-5,
  DegreesOfFreedomMethod -> "Normal", ConfidenceLevel -> .95,
  ProgressReporting -> Automatic, EvaluationMonitor -> None,
  StepMonitor -> None
};

Options[NonlinearMixedEffectsModelFit] = {
  Method -> "ML", Weights -> Automatic, LinearOffsetFunction -> None,
  MissingDataMethod -> "Exclude", ResidualCorrelation -> None,
  ResidualGrouping -> Automatic, ResidualCovariate -> Automatic,
  VarianceFunction -> "Identity", VarianceCovariate -> Automatic,
  VarianceStrata -> Automatic, LikelihoodApproximation -> "Laplace",
  QuadratureOrder -> 7, MaxQuadraturePoints -> 200000,
  MaxIterations -> 600, InnerMaxIterations -> 120,
  AccuracyGoal -> Automatic, PrecisionGoal -> Automatic,
  WorkingPrecision -> MachinePrecision, OptimizationMethod -> Automatic,
  (* lme4's default scaled-gradient check is 0.002.  The nonlinear public
     wrapper uses 0.00005: forty times tighter, while avoiding false failure
     labels for reference-quality finite fits at machine precision. *)
  OptimizationStarts -> 3, ConvergenceTolerance -> 5. 10.^-5,
  DegreesOfFreedomMethod -> "Normal", ConfidenceLevel -> .95,
  ProgressReporting -> Automatic, EvaluationMonitor -> None,
  StepMonitor -> None
};

Options[MixedEffectsModel] = {IncludeRandomEffects -> True,
  NewGroupAction -> "Population"};
Options[MixedEffectsFamily] = {LinkFunction -> Automatic};

Begin["`Private`"];

ClearAll[paFiniteQ, paFastRealArrayQ, paRealMatrixQ, paRealVectorQ, paSafeCorrelation, paOptionAssociation, paNormalizeRandomSpecifications,
  paTermLabel, paEvaluateFixedDesign, paBuildRandomStructures,
  paSparseColumnJoin, paSparseBlockDiagonal, paBuildLambda,
  paInitialTheta, paGaussianInitial, paThetaDiagonalPositions, paEvaluateRows,
  paBuildResidualBlocks, paNumericalOptimize, paNumericalGradient,
  paProjectedGradient, paRandomCovariances, paRandomEffectAssociations,
  paNormalInference, paDenseMarginalCovariance, paGaussianInference,
  paParameterEntries, paPublicProperties, paMakeModel, paProperty,
  paPredictionAssociation, paPointOffset, paPredict, paModelCall,
  paGeneralizedInitialBeta, paSubsetPreprocess, paResolveTrials,
  paResolvePublicFamily, paMarginalMeans, paFitGaussian, paFitGeneralized,
  paAdaptiveGradient, paAdaptiveDerivative, paMarginalFixedCovariance,
  paLogistic, paResidualParameterization, paDecodeResidualSettings,
  paKenwardRogerNaturalDerivatives,
  paFamilyResponseMean,
  paFitSummaryBoxes, pnNormalizeStarts, pnBuildStructures, pnInitialTheta,
  pnBuildDesign, pnMarginalMeans, pnUnavailableInference, pnScaledOptimize, pnPredict,
  pnFitNonlinear, paCoordinatePolish, paProgressEnabledQ, paProgressNotify, paCheckVariables,
  paNormalizeCorrelationSpec, paNormalizeVarianceSpec,
  paWithProgress, paRunUserMonitor];

paFiniteQ[x_] := Quiet[TrueQ[NumericQ[N[x]] && Im[N[x]] == 0 &&
    -Infinity < N[x] < Infinity]];

(* Array-level validation: one packing attempt instead of an elementwise
   predicate.  Arrays that do not pack fall back to the elementwise test, so
   the set of accepted arrays is unchanged. *)
paFastRealArrayQ[a_] := Module[{values, packed},
  values = Which[
    Head[a] === SparseArray, Flatten[{a["NonzeroValues"], a["Background"]}],
    ListQ[a], a,
    True, Return[False]];
  If[values === {}, Return[True]];
  packed = Quiet[Developer`ToPackedArray[N[values]]];
  Developer`PackedArrayQ[packed, Real] &&
    TrueQ[Total[Abs[packed], Infinity] < Infinity]
];
paRealMatrixQ[m_] := MatrixQ[m] &&
  (paFastRealArrayQ[m] || MatrixQ[m, paFiniteQ]);
paRealVectorQ[v_] := VectorQ[v] &&
  (paFastRealArrayQ[v] || VectorQ[v, paFiniteQ]);

paSafeCorrelation[covariance_?MatrixQ] := Module[{sd},
  sd = Sqrt[Clip[Diagonal[N[covariance]], {0., Infinity}]];
  Table[If[sd[[i]] == 0. || sd[[j]] == 0., Indeterminate,
    covariance[[i, j]]/(sd[[i]] sd[[j]])],
    {i, Length[sd]}, {j, Length[sd]}]
];

paOptionAssociation[head_Symbol, rules_List] := Module[{defaults, unknown},
  defaults = Association[Options[head]];
  unknown = Select[First /@ rules, !MemberQ[Keys[defaults], #] &];
  If[unknown =!= {}, Message[head::optx, First[unknown], head]; Return[$Failed]];
  With[{precision = Lookup[Association[rules], WorkingPrecision, MachinePrecision]},
    If[!MatchQ[precision, MachinePrecision | Automatic] &&
        precision =!= $MachinePrecision, Message[head::wprec, precision]]];
  Join[defaults, Association[rules]]
];

(* Model variables are ordinary symbols used as replacement-rule left sides.
   A symbol that already has a value has been replaced by that value before the
   fitting function sees it, which silently changes the model. *)
paCheckVariables[head_Symbol, variables_List] := Module[
  {bad = Flatten[Position[variables, _?(NumericQ[#] || ListQ[#] &), {1}, Heads -> False]]},
  Which[
    bad =!= {}, Message[head::varval, bad]; False,
    !DuplicateFreeQ[variables], Message[head::vardup, variables]; False,
    True, True]
];

paProgressEnabledQ[value_] := Which[
  TrueQ[value], True,
  value === False, False,
  value === Automatic,
    Quiet[Check[TrueQ[$Notebooks], False]] && $ProgressReporting =!= False,
  True, False
];

paProgressNotify[settings_Association, update_Association] := Module[{callback},
  callback = Lookup[settings, "ProgressCallback", None];
  If[Head[callback] === Function, Quiet[Check[callback[update], Null]]];
  Null
];

(* EvaluationMonitor and StepMonitor follow the standard numerical-function
   convention: use RuleDelayed when the monitor has side effects.  They are
   intentionally evaluated outside Quiet so user output remains visible. *)
paRunUserMonitor[settings_Association, key_Symbol] :=
  If[KeyExistsQ[settings, key], settings[key], Null];

paWithProgress[label_String, settings_Association, worker_Function] := Module[
  {state = <|"Stage" -> "Preparing model", "EvaluationCount" -> 0,
      "BestObjective" -> Infinity, "CurrentStart" -> 0,
      "TotalStarts" -> Lookup[settings, OptimizationStarts, 1]|>,
   started = AbsoluteTime[], callback, localSettings, panel, enabled},
  enabled = paProgressEnabledQ[Lookup[settings, ProgressReporting, Automatic]];
  callback = Function[update, state = Join[state, update]];
  localSettings = Join[settings, <|"ProgressCallback" -> callback|>];
  If[!enabled, Return[worker[localSettings]]];
  panel = Framed[Grid[{
      {ProgressIndicator[Appearance -> "Percolate"], SpanFromLeft},
      {Style[label, Bold], Dynamic[Lookup[state, "Stage", "Working"]]},
      {"Objective evaluations", Dynamic[Lookup[state, "EvaluationCount", 0]]},
      {"Best objective", Dynamic[With[{v = Lookup[state, "BestObjective", Infinity]},
          If[NumericQ[v] && v < Infinity, NumberForm[v, {10, 5}], "—"]]]},
      {"Optimization start", Dynamic[Row[{Lookup[state, "CurrentStart", 0],
          " / ", Lookup[state, "TotalStarts", 1]}]]},
      {"Elapsed", Dynamic[Clock[1.]; Row[{Round[AbsoluteTime[] - started], " s"}]]}
    }, Alignment -> {{Left, Left}}, Spacings -> {1.5, .55}],
    FrameStyle -> GrayLevel[.82], Background -> GrayLevel[.98],
    RoundingRadius -> 4, FrameMargins -> 8];
  Monitor[worker[localSettings], panel]
];

paNormalizeRandomSpecifications[spec_] := Module[{multiple},
  multiple = ListQ[spec] && spec =!= {} &&
    AllTrue[spec, ListQ[#] && Length[#] == 2 && ListQ[First[#]] &];
  If[multiple, spec, {spec}]
];

paTermLabel[term_] := ToString[Unevaluated[term], InputForm];

paEvaluateFixedDesign[terms_List, rules_List] := Module[{x},
  If[terms === {}, Return[$Failed]];
  x = Quiet[Check[N[(terms /. #)] & /@ rules, $Failed]];
  If[x === $Failed || !paRealMatrixQ[x] ||
      Dimensions[x] =!= {Length[rules], Length[terms]}, $Failed, x]
];

paSparseColumnJoin[mats_List] := Module[{n},
  If[mats === {}, Return[SparseArray[{}, {0, 0}]]];
  n = First[Dimensions[First[mats]]];
  If[!AllTrue[mats, First[Dimensions[#]] == n &], Return[$Failed]];
  (* Join at level 2 is implemented natively for SparseArray and avoids the
     repeated rule-list copying of a hand-built horizontal concatenation. *)
  SparseArray@Fold[Join[#1, #2, 2] &, SparseArray[{}, {n, 0}],
    SparseArray /@ mats]
];

paSparseBlockDiagonal[mats_List] := Module[{offset = 0, rules = {}, size},
  If[mats === {}, Return[SparseArray[{}, {0, 0}]]];
  Do[
    If[Length[Dimensions[m]] =!= 2 || First[Dimensions[m]] =!= Last[Dimensions[m]],
      Return[$Failed]];
    rules = Join[rules, Cases[ArrayRules[SparseArray[m]],
      ({i_Integer, j_Integer} -> value_) :> ({offset + i, offset + j} -> value)]];
    offset += First[Dimensions[m]], {m, mats}];
  size = offset; SparseArray[rules, {size, size}]
];

paBuildRandomStructures[spec_, rules_List] := Module[
  {specs = paNormalizeRandomSpecifications[spec], labels, seen = <||>,
   structures, column = 1, theta = 1},
  If[!AllTrue[specs, ListQ[#] && Length[#] == 2 && ListQ[First[#]] &&
      First[#] =!= {} &], Return[$Failed]];
  labels = paTermLabel /@ specs[[All, 2]];
  labels = Table[seen[labels[[i]]] = Lookup[seen, labels[[i]], 0] + 1;
    If[Count[labels, labels[[i]]] == 1, labels[[i]],
      labels[[i]] <> " #" <> ToString[seen[labels[[i]]]]], {i, Length[labels]}];
  structures = MapThread[Function[{entry, label}, Module[
      {terms = Flatten[{entry[[1]]}], groupExpression = entry[[2]], r, groups,
       sparse, q, localThetaCount, out},
      r = Quiet[Check[N[(terms /. #)] & /@ rules, $Failed]];
      groups = Quiet[Check[(groupExpression /. #) & /@ rules, $Failed]];
      If[r === $Failed || groups === $Failed || !paRealMatrixQ[r] ||
          Dimensions[r] =!= {Length[rules], Length[terms]} ||
          AnyTrue[groups, MatchQ[#, _Missing] &], Return[$Failed]];
      sparse = gaussianSparseRandomDesign[r, groups]; If[sparse === $Failed, Return[$Failed]];
      q = Length[terms]; localThetaCount = q (q + 1)/2;
      out = <|"Label" -> label, "Terms" -> terms,
        "TermLabels" -> (paTermLabel /@ terms),
        "GroupExpression" -> groupExpression, "GroupsForRows" -> groups,
        "GroupLevels" -> sparse["GroupLevels"],
        "GroupIndex" -> sparse["GroupIndex"],
        "GroupCount" -> sparse["GroupCount"], "TermsPerGroup" -> q,
        "TermDesign" -> r, "DesignMatrix" -> sparse["DesignMatrix"],
        "ColumnRange" -> Range[column, column + sparse["GroupCount"] q - 1],
        "ThetaRange" -> Range[theta, theta + localThetaCount - 1]|>;
      column += sparse["GroupCount"] q; theta += localThetaCount; out
    ]], {specs, labels}];
  If[MemberQ[structures, $Failed], $Failed, structures]
];

paInitialTheta[structures_List, scale_: .5] := Flatten@Table[
  With[{q = structure["TermsPerGroup"]}, Flatten@Table[
    If[i == j, N[scale], 0.], {i, q}, {j, i}]], {structure, structures}];

(* A data-driven analogue of lme4's profiled covariance start.  Groupwise
   LeastSquares estimates provide an empirical covariance scale; the remaining
   within-group residual supplies sigma.  This is deterministic and uses the
   same Cholesky convention as gaussianLambdaFromTheta. *)
paGaussianInitial[x_?MatrixQ, y_List, structures_List] := Module[
  {beta, residual, coefficients, centered, covariance, lowerFactors = {},
   rows, q, fitted, sigma, ridge},
  beta = Quiet[Check[LeastSquares[x, y], PseudoInverse[x].y]];
  residual = N[y - x.beta];
  Do[
    q = structure["TermsPerGroup"];
    coefficients = Table[
      rows = Flatten@Position[structure["GroupIndex"], g];
      Quiet[Check[LeastSquares[structure["TermDesign"][[rows]], residual[[rows]]],
        PseudoInverse[structure["TermDesign"][[rows]]].residual[[rows]]]],
      {g, structure["GroupCount"]}];
    If[!paRealMatrixQ[coefficients], Return[$Failed]];
    centered = coefficients - ConstantArray[Mean[coefficients],
      structure["GroupCount"]];
    ridge = Max[Mean[residual^2], 10.^-8] 10.^-6;
    covariance = If[structure["GroupCount"] > 1,
      Transpose[centered].centered/(structure["GroupCount"] - 1),
      ConstantArray[0., {q, q}]] + ridge IdentityMatrix[q];
    AppendTo[lowerFactors, Quiet[Check[
      Transpose[CholeskyDecomposition[N[covariance]]],
      Sqrt[Max[Mean[residual^2], 10.^-6]] IdentityMatrix[q]]]];
    fitted = MapThread[Dot, {structure["TermDesign"],
      coefficients[[structure["GroupIndex"]]]}];
    residual -= fitted,
    {structure, structures}];
  (* Near-deterministic toy data can be interpolated exactly by groupwise
     regressions.  Keep the start away from the sigma=0 corner; optimization
     may still reach that boundary when supported by the likelihood. *)
  sigma = Max[Sqrt[Mean[residual^2]], StandardDeviation[N[y]] .05,
    10.^-5];
  <|"Theta" -> Flatten@Map[Function[lower,
      Flatten@Table[lower[[i, j]]/sigma, {i, Length[lower]}, {j, i}]],
    lowerFactors], "Sigma" -> N[sigma]|>
];

paThetaDiagonalPositions[structures_List] := Flatten@Table[
  With[{start = First[structure["ThetaRange"]], q = structure["TermsPerGroup"]},
    start - 1 + Table[i (i + 1)/2, {i, q}]], {structure, structures}];

paBuildLambda[theta_List, structures_List] := Module[{blocks},
  blocks = Table[gaussianLambdaFromTheta[theta[[structure["ThetaRange"]]],
      structure["TermsPerGroup"], structure["GroupCount"]],
    {structure, structures}];
  If[MemberQ[blocks, $Failed], $Failed, paSparseBlockDiagonal[blocks]]
];

paEvaluateRows[spec_, rules_List, default_, numeric_: True] := Module[{values},
  values = Which[
    spec === Automatic || spec === None, ConstantArray[default, Length[rules]],
    numeric && paFiniteQ[spec], ConstantArray[N[spec], Length[rules]],
    ListQ[spec] && Length[spec] == Length[rules], spec,
    Head[spec] === Function, Quiet[Check[spec[Association[#]] & /@ rules, $Failed]],
    True, Quiet[Check[(spec /. #) & /@ rules, $Failed]]
  ];
  If[values === $Failed || !ListQ[values] || Length[values] =!= Length[rules] ||
      (numeric && !paRealVectorQ[values]), $Failed, If[numeric, N[values], values]]
];

paBuildResidualBlocks[settings_Association, prep_Association, sigma_, structures_List] := Module[
  {rules = prep["Rules"], groups, covariate, varianceCovariate, strata, scales},
  groups = If[settings[ResidualGrouping] === Automatic,
    If[structures === {}, ConstantArray["All", Length[rules]],
      structures[[1]]["GroupsForRows"]],
    paEvaluateRows[settings[ResidualGrouping], rules, "All", False]];
  covariate = If[settings[ResidualCovariate] === Automatic, Automatic,
    paEvaluateRows[settings[ResidualCovariate], rules, 0., False]];
  varianceCovariate = If[settings[VarianceCovariate] === Automatic,
    ConstantArray[1., Length[rules]],
    paEvaluateRows[settings[VarianceCovariate], rules, 1., True]];
  strata = If[settings[VarianceStrata] === Automatic, Automatic,
    paEvaluateRows[settings[VarianceStrata], rules, "All", False]];
  If[MemberQ[{groups, covariate, varianceCovariate, strata}, $Failed], Return[$Failed]];
  scales = gaussianVarianceScale[settings[VarianceFunction], varianceCovariate, strata];
  If[scales === $Failed, Return[$Failed]];
  gaussianResidualBlocks[settings[ResidualCorrelation], groups, covariate,
    sigma, scales, prep["Weights"]]
];

paLogistic[x_?paFiniteQ] := If[x >= 0., 1./(1. + Exp[-x]),
  With[{z = Exp[x]}, z/(1. + z)]];

(* nlme estimates unconstrained corStruct/varFunc coefficients jointly with
   covariance parameters.  This compact codec follows that policy for the
   practically important scalar structures.  Numeric values remain fixed;
   Automatic values (and omitted canonical parameters) are estimated on an
   unconstrained raw scale. *)
(* {"AR1", Automatic} and {"Power", Automatic} are the documented short forms
   for an estimated parameter.  They are rewritten to the Association form the
   parameter planner understands; every other specification is unchanged. *)
paNormalizeCorrelationSpec[{type : "AR1" | "ContinuousAR1", Automatic}] :=
  <|"Type" -> type, "Phi" -> Automatic|>;
paNormalizeCorrelationSpec[{"CompoundSymmetry", Automatic}] :=
  <|"Type" -> "CompoundSymmetry", "Rho" -> Automatic|>;
paNormalizeCorrelationSpec[{type : "Exponential" | "Gaussian" | "Spherical", Automatic}] :=
  <|"Type" -> type, "Range" -> Automatic|>;
paNormalizeCorrelationSpec[spec_] := spec;
paNormalizeVarianceSpec[{type : "Power" | "Exponential", Automatic}] :=
  <|"Type" -> type, "Power" -> Automatic|>;
paNormalizeVarianceSpec[{"ConstantPower", Automatic, Automatic}] :=
  <|"Type" -> "ConstantPower", "Constant" -> Automatic, "Power" -> Automatic|>;
paNormalizeVarianceSpec[spec_] := spec;

(* A quadrature grid that exceeds MaxQuadraturePoints is a structural
   property of the design, not of one parameter point: every objective
   evaluation fails in the same way.  Report it once, explicitly. *)
paQuadratureGridFailureQ[value_] := MatchQ[value,
  Failure[tag_String /; StringEndsQ[tag, "QuadratureGridTooLarge"], _Association]];
paQuadratureGridMessage[symbol_, failure_, settings_Association] :=
  With[{info = failure[[2]]},
    Message[MessageName[symbol, "quadpts"], settings[QuadratureOrder],
      Lookup[info, "PointCount", Missing[]], Lookup[info, "Dimension", Missing[]],
      settings[MaxQuadraturePoints]]];

paResidualParameterization[settings_Association, prep_Association,
    structures_List] := Module[
  {correlation = paNormalizeCorrelationSpec[settings[ResidualCorrelation]],
   variance = paNormalizeVarianceSpec[settings[VarianceFunction]],
   plan = {}, type, groups, counts, lower, ratios, strata, levels, add},
  add[target_, path_, name_, initial_, transform_] := AppendTo[plan,
    <|"Target" -> target, "Path" -> path, "Name" -> name,
      "Initial" -> N[initial], "Transform" -> transform|>];
  If[AssociationQ[correlation],
    type = ToString[Lookup[correlation, "Type", "None"]];
    Switch[type,
      "AR1",
        If[!KeyExistsQ[correlation, "Phi"], correlation = Join[correlation, <|"Phi" -> Automatic|>]];
        If[correlation["Phi"] === Automatic,
          add["Correlation", {"Phi"}, "ResidualCorrelation.Phi", ArcTanh[.1], Tanh]],
      "ContinuousAR1",
        If[!KeyExistsQ[correlation, "Phi"], correlation = Join[correlation, <|"Phi" -> Automatic|>]];
        If[correlation["Phi"] === Automatic,
          add["Correlation", {"Phi"}, "ResidualCorrelation.Phi", Log[.3/.7], paLogistic]],
      "CompoundSymmetry",
        If[!KeyExistsQ[correlation, "Rho"], correlation = Join[correlation, <|"Rho" -> Automatic|>]];
        groups = If[settings[ResidualGrouping] === Automatic,
          If[structures === {}, ConstantArray["All", Length[prep["Rules"]]],
            structures[[1]]["GroupsForRows"]],
          paEvaluateRows[settings[ResidualGrouping], prep["Rules"], "All", False]];
        counts = If[groups === $Failed, {Length[prep["Rules"]]}, Counts[groups] // Values];
        lower = If[Max[counts] <= 1, -.999, -1./(Max[counts] - 1.) + 10.^-7];
        If[correlation["Rho"] === Automatic,
          add["Correlation", {"Rho"}, "ResidualCorrelation.Rho", 0.,
            With[{lo = lower}, Function[u, lo + (1. - lo) paLogistic[u]]]]],
      "Exponential" | "Gaussian" | "Spherical",
        If[!KeyExistsQ[correlation, "Range"], correlation = Join[correlation, <|"Range" -> Automatic|>]];
        If[correlation["Range"] === Automatic,
          add["Correlation", {"Range"}, "ResidualCorrelation.Range", 0., Exp]];
        If[Lookup[correlation, "Nugget", None] === Automatic,
          add["Correlation", {"Nugget"}, "ResidualCorrelation.Nugget", -2., paLogistic]],
      _, Null]
  ];
  If[AssociationQ[variance],
    type = ToString[Lookup[variance, "Type", "Identity"]];
    Switch[type,
      "Power" | "Exponential",
        If[!KeyExistsQ[variance, "Power"], variance = Join[variance, <|"Power" -> Automatic|>]];
        If[variance["Power"] === Automatic,
          add["Variance", {"Power"}, "VarianceFunction.Power", 0., Identity]],
      "ConstantPower",
        If[!KeyExistsQ[variance, "Constant"], variance = Join[variance, <|"Constant" -> Automatic|>]];
        If[!KeyExistsQ[variance, "Power"], variance = Join[variance, <|"Power" -> Automatic|>]];
        If[variance["Constant"] === Automatic,
          add["Variance", {"Constant"}, "VarianceFunction.Constant", Log[.1], Exp]];
        If[variance["Power"] === Automatic,
          add["Variance", {"Power"}, "VarianceFunction.Power", 0., Identity]],
      "ByLevel",
        ratios = Lookup[variance, "Ratios", Automatic];
        strata = If[settings[VarianceStrata] === Automatic, $Failed,
          paEvaluateRows[settings[VarianceStrata], prep["Rules"], "All", False]];
        If[ratios === Automatic && strata =!= $Failed,
          levels = Rest[DeleteDuplicates[strata]];
          ratios = AssociationThread[levels, ConstantArray[Automatic, Length[levels]]];
          variance = Join[variance, <|"Ratios" -> ratios|>]];
        If[AssociationQ[ratios], Do[If[ratios[level] === Automatic,
          add["Variance", {"Ratios", level}, "VarianceFunction.Ratio[" <>
            ToString[level, InputForm] <> "]", 0., Exp]], {level, Keys[ratios]}]],
      _, Null]
  ];
  <|"Plan" -> plan, "Initial" -> Lookup[plan, "Initial", {}],
    "BaseSettings" -> Join[settings, <|ResidualCorrelation -> correlation,
      VarianceFunction -> variance|>], "Names" -> Lookup[plan, "Name", {}]|>
];

paDecodeResidualSettings[parameterization_Association, raw_List] := Module[
  {settings = parameterization["BaseSettings"], correlation, variance, plan,
   value},
  plan = parameterization["Plan"];
  If[Length[raw] =!= Length[plan], Return[$Failed]];
  correlation = settings[ResidualCorrelation]; variance = settings[VarianceFunction];
  Do[value = plan[[i, "Transform"]][raw[[i]]];
    If[!paFiniteQ[value], Return[$Failed]];
    If[plan[[i, "Target"]] === "Correlation",
      correlation = ReplacePart[correlation, plan[[i, "Path"]] -> value],
      variance = ReplacePart[variance, plan[[i, "Path"]] -> value]],
    {i, Length[plan]}];
  Join[settings, <|ResidualCorrelation -> correlation, VarianceFunction -> variance|>]
];

paAdaptiveDerivative[f_, point_List, index_Integer, constrained_List,
    baseStep_] := Module[
  {e = UnitVector[Length[point], index], boundary, f0, estimates = {}, h,
   coarse, fine, extrapolated, error, safe, best, plus, minus, plusHalf,
   minusHalf, plusTwice},
  boundary = MemberQ[constrained, index] && point[[index]] <= baseStep;
  safe[value_] := paFiniteQ[value] && Abs[value] < 10.^90;
  f0 = f[point]; If[!safe[f0], Return[$Failed]];
  Do[h = multiplier baseStep;
    plus = f[point + h e]; plusHalf = f[point + (h/2.) e];
    If[boundary,
      plusTwice = f[point + 2. h e];
      If[And @@ (safe /@ {plus, plusHalf, plusTwice}),
        coarse = (-3. f0 + 4. plus - plusTwice)/(2. h);
        fine = (-3. f0 + 4. plusHalf - plus)/h,
        coarse = fine = Indeterminate],
      minus = f[point - h e]; minusHalf = f[point - (h/2.) e];
      If[And @@ (safe /@ {plus, minus, plusHalf, minusHalf}),
        coarse = (plus - minus)/(2. h); fine = (plusHalf - minusHalf)/h,
        (* A failed probe can occur close to a positive-definiteness boundary.
           Use the second-order feasible direction rather than losing the
           entire convergence audit. *)
        plusTwice = f[point + 2. h e];
        If[And @@ (safe /@ {plus, plusHalf, plusTwice}),
          coarse = (-3. f0 + 4. plus - plusTwice)/(2. h);
          fine = (-3. f0 + 4. plusHalf - plus)/h,
          coarse = fine = Indeterminate]]];
    If[safe[coarse] && safe[fine],
      extrapolated = fine + (fine - coarse)/3.; error = Abs[fine - coarse]/3.;
      AppendTo[estimates, <|"Derivative" -> N[extrapolated],
        "Error" -> N[error], "Step" -> N[h/2.],
        "BoundaryFormula" -> boundary|>]],
    (* Span both truncation-error and narrow feasible neighborhoods.  The
       smaller stencils are essential for nearly singular correlated random
       effects, where a mathematically valid parameter perturbation can still
       make the numerical factorization too ill-conditioned. *)
    {multiplier, {1., 2., .5, .25, .125, .0625}}];
  If[estimates === {}, $Failed, First@SortBy[estimates, #["Error"] &]]
];

paAdaptiveGradient[f_, point_List, constrained_List, tolerance_] := Module[
  {base, results},
  results = Table[base = Clip[10.^-4 (1. + Abs[point[[i]]]),
      {2. 10.^-5, 2. 10.^-3 (1. + Abs[point[[i]]])}];
    paAdaptiveDerivative[f, point, i, constrained, base], {i, Length[point]}];
  If[MemberQ[results, $Failed], Return[$Failed]];
  <|"Gradient" -> Lookup[results, "Derivative"],
    "Error" -> Lookup[results, "Error"], "Step" -> Lookup[results, "Step"],
    "BoundaryFormula" -> Lookup[results, "BoundaryFormula"]|>
];

paNumericalGradient[f_, point_List, constrained_List] := Module[{result},
  result = paAdaptiveGradient[f, point, constrained, 10.^-6];
  If[result === $Failed, $Failed, result["Gradient"]]
];

(* REML objectives can be extremely flat at machine precision: a simplex may
   satisfy its function-value criterion while retaining a detectable score.
   A bounded Hooke-Jeeves coordinate polish reduces that score using only
   feasible objective comparisons, without relaxing the convergence test. *)
paCoordinatePolish[f_, initial_List, constrained_List, rounds_Integer : 24,
    scale_ : .002] :=
 Module[{point = N[initial], value, steps, candidates, best, improved, e, round = 0},
  value = f[point];
  If[!paFiniteQ[value] || value >= 10.^90, Return[<|"Point" -> point,
    "Value" -> value, "Rounds" -> 0|>]];
  steps = N[scale] (1. + Abs[point]);
  Do[
    improved = False;
    Do[
      e = UnitVector[Length[point], i];
      candidates = {{value, point}, {f[point + steps[[i]] e],
          point + steps[[i]] e}};
      If[!MemberQ[constrained, i] || point[[i]] >= steps[[i]],
        AppendTo[candidates, {f[point - steps[[i]] e],
          point - steps[[i]] e}]];
      candidates = Select[candidates, paFiniteQ[First[#]] && First[#] < 10.^90 &];
      best = First@SortBy[candidates, First];
      If[First[best] < value - 10.^-12,
        value = First[best]; point = Last[best]; improved = True],
      {i, Length[point]}];
    If[!improved, steps /= 2., steps *= .8];
    If[Max[steps/(1. + Abs[point])] < 2. 10.^-7, Break[]],
    {round, rounds}];
  <|"Point" -> point, "Value" -> value, "Rounds" -> round|>
];

(* glmmTMB obtains fixed-effect uncertainty from the curvature of the
   integrated marginal objective, not from the conditional PIRLS block.  The
   active-coordinate Hessian below does the same; variance coordinates on an
   exact zero boundary are excluded according to constrained-likelihood
   asymptotics. *)
paMarginalFixedCovariance[evaluator_, optimum_List, fixedCount_Integer,
    constrained_List] := Module[
  {activeNuisance, active, activePoint, inject, objective, steps, hessians,
   valid, hessian, covariance, fixedCovariance, singularValues},
  activeNuisance = Select[Range[fixedCount + 1, Length[optimum]],
    !MemberQ[constrained, #] || optimum[[#]] > 10.^-6 &];
  active = Join[Range[fixedCount], activeNuisance]; activePoint = optimum[[active]];
  inject[v_List] := ReplacePart[optimum, Thread[active -> v]];
  objective[v_List] := Module[{result = Quiet[Check[evaluator[inject[v]], $Failed]]},
    If[AssociationQ[result] && paFiniteQ[Lookup[result, "NegativeLogLikelihood", $Failed]],
      N[result["NegativeLogLikelihood"]], 10.^100]];
  steps = (1. + Abs[activePoint]) # & /@ {2. 10.^-4, 5. 10.^-4};
  hessians = Quiet[Check[centralDifferenceHessian[objective, activePoint, #],
      $Failed] & /@ steps];
  valid = Select[hessians, MatrixQ[#, paFiniteQ] && Max[Abs[Flatten[#]]] < 10.^90 &];
  If[valid === {}, Return[Failure["MarginalHessianFailure", <||>]]];
  (* The larger step is less sensitive to inner-mode numerical noise.  Agreement
     with the smaller step is retained as an explicit diagnostic. *)
  hessian = N[(Last[valid] + Transpose[Last[valid]])/2.];
  covariance = inferencePseudoInverse[hessian, 10.^-9];
  fixedCovariance = covariance[[Range[fixedCount], Range[fixedCount]]];
  If[!paRealMatrixQ[fixedCovariance] ||
      Min[Diagonal[fixedCovariance]] <= 0.,
    Return[Failure["NonPositiveFixedCovariance", <|
      "HessianEigenvalues" -> Eigenvalues[hessian]|>]]];
  singularValues = SingularValueList[hessian];
  <|"Covariance" -> fixedCovariance, "FullActiveCovariance" -> covariance,
    "Hessian" -> hessian, "ActiveParameterIndices" -> active,
    "BoundaryParameterIndices" -> Complement[Range[Length[optimum]], active],
    "HessianEigenvalues" -> Eigenvalues[hessian],
    "HessianConditionNumber" -> If[Min[singularValues] <= 0., Infinity,
      Max[singularValues]/Min[singularValues]],
    "FiniteDifferenceAgreement" -> If[Length[valid] >= 2,
      Norm[valid[[-1]] - valid[[-2]], "Frobenius"]/
        Max[1., Norm[valid[[-1]], "Frobenius"]], Missing["NotAvailable"]]|>
];

paProjectedGradient[gradient_List, point_List, constrained_List] := MapIndexed[
  If[MemberQ[constrained, First[#2]] && point[[First[#2]]] <= 10.^-7 && #1 > 0.,
    0., #1] &, gradient];

paNumericalOptimize[f_, initial_List, constrained_List, settings_Association] := Module[
  {parameters = Table[Module[{mixedParameter}, mixedParameter],
     {Length[initial]}], objective,
   rawObjective, toNatural, toRaw,
   starts = settings[OptimizationStarts], method = settings[OptimizationMethod],
   maximum = settings[MaxIterations], accuracy = settings[AccuracyGoal],
   precision = settings[PrecisionGoal], tolerance = settings[ConvergenceTolerance],
   candidates, counter = 0, values, value, gradientResult, gradient, gradientError,
   projected, scaledNorm, scaledError, stationarityThreshold, best, successful,
   call, start, rawStart, rawValues, cache = <||>, cacheKey, cached,
   effectiveMethod, centeredObjective, centeredRules, initialSimplex,
   auditObjective, polish, polishRounds, polishScale, bestSoFar = Infinity,
   currentStart = 0},
  If[!IntegerQ[starts] || starts < 1 || !IntegerQ[maximum] || maximum < 1 ||
      !paFiniteQ[tolerance] || tolerance <= 0., Return[$Failed]];
  objective[v_?(VectorQ[#, paFiniteQ] &)] := Module[{answer},
    cacheKey = ToString[Round[N[v], 10.^-12], InputForm];
    cached = Lookup[cache, cacheKey, Missing["NotCached"]];
    If[!MissingQ[cached], Return[cached]];
    counter++;
    answer = Quiet[Check[f[N[v]], $Failed]];
    If[AssociationQ[answer], answer = Lookup[answer, "NegativeLogLikelihood", $Failed]];
    answer = If[paFiniteQ[answer], N[answer], 10.^100];
    If[answer < bestSoFar, bestSoFar = answer];
    paProgressNotify[settings, <|"Stage" -> "Optimizing marginal likelihood",
      "EvaluationCount" -> counter, "BestObjective" -> bestSoFar,
      "CurrentStart" -> currentStart, "TotalStarts" -> starts|>];
    paRunUserMonitor[settings, EvaluationMonitor];
    AssociateTo[cache, cacheKey -> answer]; answer];
  (* Squared coordinates give an unconstrained smooth optimizer access to the
     exact zero-variance boundary.  This avoids finite-difference probes at
     illegal negative Cholesky diagonals, which can make constrained
     FindMinimum falsely settle on the penalty value. *)
  toNatural[raw_List] := ReplacePart[N[raw],
    Thread[constrained -> (N[raw[[constrained]]]^2)]];
  toRaw[natural_List] := ReplacePart[N[natural],
    Thread[constrained -> Sqrt[Clip[N[natural[[constrained]]], {0., Infinity}]]]];
  rawObjective[v_?(VectorQ[#, paFiniteQ] &)] := objective[toNatural[v]];
  candidates = Table[
    currentStart = k;
    paProgressNotify[settings, <|"Stage" -> "Optimizing marginal likelihood",
      "CurrentStart" -> k, "TotalStarts" -> starts|>];
    start = If[k == 1, N[initial], N[initial + .15 Sin[(k - 1) Range[Length[initial]]]]];
    If[constrained =!= {}, start[[constrained]] = Clip[start[[constrained]], {0., Infinity}]];
    rawStart = toRaw[start];
    effectiveMethod = Replace[method, Automatic -> "NelderMead"];
    (* FindMinimum can emit fmmp/fmlns while still returning its best finite
       iterate.  lme4 and statsmodels likewise retain an optimizer result and
       judge it with explicit post-fit gradients/Hessians.  Validate the
       returned value below instead of discarding it merely because a
       nonfatal message was issued. *)
    If[effectiveMethod === "NelderMead",
      centeredObjective[v_?(VectorQ[#, paFiniteQ] &)] := rawObjective[v + rawStart];
      initialSimplex = Prepend[Table[.08 UnitVector[Length[parameters], i],
        {i, Length[parameters]}], ConstantArray[0., Length[parameters]]];
      (* No CheckAbort here: a user abort
         must stop the fit rather than be absorbed and followed by the next
         optimization start.  Nonfatal optimizer messages are quieted and the
         returned value is validated below. *)
      call = Quiet[NMinimize[centeredObjective[parameters], parameters,
          Method -> {"NelderMead", "InitialPoints" -> initialSimplex,
            "PostProcess" -> False}, MaxIterations -> maximum,
          AccuracyGoal -> accuracy, PrecisionGoal -> precision]],
      call = Quiet[FindMinimum[rawObjective[parameters],
          Evaluate[MapThread[{#1, #2} &, {parameters, rawStart}]],
          Method -> effectiveMethod, MaxIterations -> maximum,
          AccuracyGoal -> accuracy, PrecisionGoal -> precision]]];
    paRunUserMonitor[settings, StepMonitor];
    If[call === $Failed || !MatchQ[call, {_?paFiniteQ, {_Rule ..}}], Nothing,
      rawValues = N[parameters /. Last[call]];
      If[effectiveMethod === "NelderMead", rawValues += rawStart];
      values = toNatural[rawValues];
      <|"Objective" -> N[First[call]], "Parameters" -> values,
        "RawParameters" -> rawValues, "RawResult" -> call, "Start" -> start,
        "OptimizerMethod" -> effectiveMethod|>],
    {k, starts}];
  successful = Cases[candidates, _Association]; If[successful === {}, Return[$Failed]];
  best = First@SortBy[successful, #["Objective"] &]; values = best["Parameters"];
  value = best["Objective"];
  If[Lookup[settings, Method, None] === "REML",
    paProgressNotify[settings, <|"Stage" -> "Refining REML optimum",
      "BestObjective" -> value|>];
    polishRounds = Lookup[settings, "CoordinatePolishRounds", 24];
    polishScale = Lookup[settings, "CoordinatePolishScale", .002];
    polish = paCoordinatePolish[objective, values, constrained,
      polishRounds, polishScale];
    If[AssociationQ[polish] && paFiniteQ[polish["Value"]] &&
        polish["Value"] <= value,
      values = polish["Point"]; value = polish["Value"];
      best = Join[best, <|"Objective" -> value, "Parameters" -> values,
        "RawParameters" -> toRaw[values],
        "PolishRounds" -> polish["Rounds"]|>]]];
  (* A deliberately infeasible finite-difference probe may emit a diagnostic
     before the adaptive stencil switches to its feasible one-sided formula.
     Preserve that valid result.  Aborts are not caught: they propagate to
     the caller like any other interrupted evaluation. *)
  auditObjective[v_?(VectorQ[#, paFiniteQ] &)] := Module[{answer},
    answer = Quiet[f[N[v]]];
    If[AssociationQ[answer],
      answer = Lookup[answer, "NegativeLogLikelihood", $Failed]];
    If[paFiniteQ[answer], N[answer], 10.^100]];
  paProgressNotify[settings, <|"Stage" -> "Checking convergence",
    "BestObjective" -> value|>];
  gradientResult = Quiet[
    paAdaptiveGradient[auditObjective, values, constrained, tolerance]];
  If[gradientResult === $Failed,
    gradient = gradientError = ConstantArray[Indeterminate, Length[values]];
    projected = ConstantArray[Indeterminate, Length[values]],
    gradient = gradientResult["Gradient"]; gradientError = gradientResult["Error"];
    projected = paProjectedGradient[gradient, values, constrained]];
  stationarityThreshold = Max[N[tolerance], 50. Sqrt[$MachineEpsilon]];
  scaledNorm = If[paRealVectorQ[projected],
    Norm[projected*(1. + Abs[values])]/(1. + Abs[value]), Infinity];
  scaledError = If[paRealVectorQ[gradientError],
    Norm[gradientError*(1. + Abs[values])]/(1. + Abs[value]), Infinity];
  Join[best, <|"Gradient" -> gradient, "ProjectedGradient" -> projected,
    "ProjectedGradientNorm" -> If[paRealVectorQ[projected], Norm[projected], Infinity],
    "ScaledProjectedGradientNorm" -> scaledNorm,
    "GradientError" -> gradientError, "ScaledGradientError" -> scaledError,
    "GradientStepSizes" -> If[AssociationQ[gradientResult], gradientResult["Step"], {}],
    "GradientReliable" -> TrueQ[paFiniteQ[scaledNorm] && paFiniteQ[scaledError] &&
      scaledError <= Max[5. stationarityThreshold,
        .25 Max[scaledNorm, stationarityThreshold]]],
    "EvaluationCount" -> counter, "StartsAttempted" -> starts,
    "StartsSucceeded" -> Length[successful],
    "Converged" -> TrueQ[paFiniteQ[scaledNorm] && paFiniteQ[scaledError] &&
      scaledNorm <= stationarityThreshold &&
      scaledError <= Max[5. stationarityThreshold, .25 Max[scaledNorm,
        stationarityThreshold]]],
    "ConvergenceTolerance" -> tolerance,
    "StationarityThreshold" -> stationarityThreshold|>]
];

paRandomCovariances[theta_List, structures_List, scale_: 1.] := Association@Table[
  structure["Label"] -> With[{l = Normal@gaussianLambdaFromTheta[
      theta[[structure["ThetaRange"]]], structure["TermsPerGroup"]]},
    N[scale^2 l.Transpose[l]]], {structure, structures}];

paRandomEffectAssociations[b_List, structures_List] := Association@Table[
  structure["Label"] -> Association@Table[
    structure["GroupLevels"][[g]] -> AssociationThread[structure["TermLabels"],
      Part[b, structure["ColumnRange"]][[(g - 1) structure["TermsPerGroup"] +
        Range[structure["TermsPerGroup"]]]]],
    {g, structure["GroupCount"]}], {structure, structures}];

paNormalInference[beta_List, covariance_?MatrixQ, labels_List, level_] := Module[
  {se = Sqrt[Clip[Diagonal[covariance], {0., Infinity}]], z, p, crit},
  z = beta/se; p = 2. (1. - CDF[NormalDistribution[], Abs[z]]);
  crit = InverseCDF[NormalDistribution[], (1. + level)/2.];
  MapThread[<|"Parameter" -> #1, "Estimate" -> #2, "StandardError" -> #3,
      "Statistic" -> #4, "StatisticType" -> "z", "DegreesOfFreedom" -> Infinity,
      "PValue" -> #5, "ConfidenceInterval" -> {#2 - crit #3, #2 + crit #3},
      "ConfidenceLevel" -> level, "Method" -> "Normal"|> &,
    {labels, beta, se, z, p}]
];

paDenseMarginalCovariance[z_, lambda_, residual_Association] := Module[
  {n = residual["ObservationCount"], r, idx, random},
  r = ConstantArray[0., {n, n}];
  Do[idx = block["Rows"]; r[[idx, idx]] = Normal[block["CovarianceMatrix"]],
    {block, residual["Blocks"]}];
  random = Normal[SparseArray[z].SparseArray[lambda].Transpose[SparseArray[lambda]].
    Transpose[SparseArray[z]]];
  N[r + random]
];

(* Kenward--Roger is derived for a covariance model that is locally linear in
   its variance parameters.  For a Gaussian model with fixed residual-shape
   settings, use the covariance elements of every random block and residual
   variance itself as those natural parameters.  This is both the statistically
   correct pbkrtest parameterization and much faster than finite-differencing
   dense V matrices in log-Cholesky coordinates. *)
paKenwardRogerNaturalDerivatives[z_, structures_List,
    residual_Association, sigma_?paFiniteQ] := Module[
  {zz = SparseArray[z], randomDerivatives = {}, localZ, q, groupCount,
   basis, blockDerivative, n = residual["ObservationCount"], rBase, rows},
  If[sigma <= 0., Return[$Failed]];
  Do[
    q = structure["TermsPerGroup"];
    groupCount = structure["GroupCount"];
    localZ = zz[[All, structure["ColumnRange"]]];
    Do[
      basis = SparseArray[If[i == j,
        {{i, i} -> 1.}, {{i, j} -> 1., {j, i} -> 1.}], {q, q}];
      blockDerivative = KroneckerProduct[
        IdentityMatrix[groupCount, SparseArray], basis];
      AppendTo[randomDerivatives,
        N[Normal[localZ.blockDerivative.Transpose[localZ]]]],
      {i, q}, {j, i, q}],
    {structure, structures}];
  rBase = ConstantArray[0., {n, n}];
  Do[
    rows = block["Rows"];
    rBase[[rows, rows]] = N[Normal[block["CovarianceMatrix"]]]/sigma^2,
    {block, residual["Blocks"]}];
  Join[randomDerivatives, {rBase}]
];

paGaussianInference[method_, beta_, phi_, x_, z_, optimum_, structures_, settings_,
    evaluator_, level_] := Module[
  {normal, covarianceParameters = optimum["Parameters"], diagonal,
   theta, sigma, lambda, residual, v, vFunction, derivatives, hessian, varCov,
   naturalInformation,
   results, one, failed = False, thetaCount, residualParameterization,
   residualCount, nuisance, localSettings},
  normal = paNormalInference[beta, phi, paTermLabel /@ settings["FixedTerms"], level];
  If[method === "Normal", Return[<|"Entries" -> normal,
    "Method" -> "Normal", "Diagnostics" -> <||>|>]];
  diagonal = paThetaDiagonalPositions[structures];
  If[AnyTrue[diagonal, covarianceParameters[[#]] <= 10.^-6 &],
    Return[<|"Entries" -> normal, "Method" -> "Normal",
      "Diagnostics" -> <|"RequestedMethod" -> method,
        "FallbackReason" -> "BoundaryCovarianceEstimate"|>|>]];
  thetaCount = Lookup[settings, "ThetaCount", Length[Most[covarianceParameters]]];
  residualParameterization = Lookup[settings, "ResidualParameterization",
    <|"Plan" -> {}, "BaseSettings" -> settings|>];
  residualCount = Length[residualParameterization["Plan"]];
  vFunction[pars_?VectorQ] := Module[{evaluation, th = Take[pars, thetaCount],
      sig = Exp[Last[pars]]},
    evaluation = evaluator[pars]; If[!AssociationQ[evaluation], Return[$Failed]];
    nuisance = If[residualCount == 0, {}, Take[pars,
      {thetaCount + 1, thetaCount + residualCount}]];
    localSettings = paDecodeResidualSettings[residualParameterization, nuisance];
    If[localSettings === $Failed, Return[$Failed]];
    lambda = paBuildLambda[th, structures];
    residual = paBuildResidualBlocks[localSettings, settings["PreprocessedData"], sig, structures];
    If[MemberQ[{lambda, residual}, $Failed], $Failed,
      paDenseMarginalCovariance[z, sig lambda, residual]]];
  v = vFunction[covarianceParameters]; If[v === $Failed, Return[<|"Entries" -> normal,
    "Method" -> "Normal", "Diagnostics" -> <|"RequestedMethod" -> method,
      "FallbackReason" -> "MarginalCovarianceFailure"|>|>]];
  If[MemberQ[{"Satterthwaite", "KenwardRoger"}, method],
    If[Lookup[settings, Method, "REML"] =!= "REML",
      Return[<|"Entries" -> normal, "Method" -> "Normal",
        "Diagnostics" -> <|"RequestedMethod" -> method,
          "FallbackReason" -> method <> "RequiresREML"|>|>]];
    If[residualCount =!= 0,
      Return[<|"Entries" -> normal, "Method" -> "Normal",
        "Diagnostics" -> <|"RequestedMethod" -> method,
          "FallbackReason" ->
            method <> "RequiresFixedResidualShapeParameters"|>|>]];
    derivatives = paKenwardRogerNaturalDerivatives[z, structures, residual,
      Exp[Last[covarianceParameters]]];
    If[derivatives === $Failed,
      Return[<|"Entries" -> normal, "Method" -> "Normal",
        "Diagnostics" -> <|"RequestedMethod" -> method,
          "FallbackReason" -> "NaturalCovarianceDerivativeFailure"|>|>]];
    naturalInformation = remlExpectedInformation[phi, v, derivatives, x];
    If[naturalInformation === $Failed,
      Return[<|"Entries" -> normal, "Method" -> "Normal",
        "Diagnostics" -> <|"RequestedMethod" -> method,
          "FallbackReason" -> "NaturalCovarianceInformationFailure"|>|>]];
    varCov = inferencePseudoInverse[naturalInformation];
    results = Table[
      one = If[method === "Satterthwaite",
        satterthwaiteInferenceFromV[beta, phi, v, derivatives, x, varCov,
          UnitVector[Length[beta], i], ConfidenceLevel -> level],
        kenwardRoger1DInference[beta, phi, v, derivatives, x,
          UnitVector[Length[beta], i], Automatic, ConfidenceLevel -> level]];
      If[one === $Failed, failed = True; normal[[i]],
        Join[<|"Parameter" -> paTermLabel[settings["FixedTerms"][[i]]]|>, one,
          <|"DegreesOfFreedom" -> one["DenominatorDegreesOfFreedom"]|>]],
      {i, Length[beta]}];
    Return[<|"Entries" -> results,
      "Method" -> If[failed, method <> "Partial", method],
      "Diagnostics" -> <|
        "CovarianceParameterization" -> "NaturalCovarianceElements",
        "VarianceParameterInformation" -> naturalInformation,
        "VarianceParameterCovariance" -> varCov,
        "MarginalCovarianceDerivatives" -> derivatives|>|>]
  ];
  <|"Entries" -> normal, "Method" -> "Normal",
    "Diagnostics" -> <|"RequestedMethod" -> method,
      "FallbackReason" -> "UnsupportedInferenceMethod"|>|>
];

paPublicProperties = {
  "Properties", "ModelType", "Method", "Approximation", "Data", "Variables",
  "Response", "IncludedRowIndices", "ExcludedRowIndices", "MissingDataMethod",
  "FixedTerms", "RandomTerms", "GroupingVariables", "GroupingFactors",
  "GroupLevels", "GroupLevelsByFactor", "FixedEffects", "BestFitParameters",
  "FixedEffectTable", "ParameterTable", "ParameterTableEntries",
  "FixedEffectCovariance", "FixedEffectCorrelationMatrix", "CovarianceMatrix",
  "RandomEffects", "RandomEffectsByFactor", "RandomEffectCovarianceMatrices",
  "RandomEffectCovariances", "RandomEffectStandardDeviations",
  "RandomEffectCorrelationMatrices", "VarianceComponents", "ResidualVariance",
  "ResidualStandardDeviation", "Dispersion", "Family", "LinkFunction",
  "Weights", "Offsets", "Trials", "DesignMatrix", "FixedEffectsDesignMatrix",
  "RandomEffectsDesignMatrix", "PopulationPredictedResponse",
  "FixedEffectPredictedResponse", "ConditionalPredictedResponse",
  "PredictedResponse", "FittedResponse", "MarginalPredictedResponse",
  "MarginalResiduals", "ConditionalResiduals", "Residuals", "PearsonResiduals",
  "DevianceResiduals", "LinearPredictor", "LogLikelihood", "Deviance", "AIC",
  "BIC", "DegreesOfFreedomMethod", "LikelihoodApproximation",
  "OptimizationResult", "ConvergenceReport", "Converged", "SingularFit",
  "Warnings", "Function", "BestFit", "BasisFunctions", "FamilyParameters",
  "ResidualCorrelation", "VarianceFunction", "ResidualParameterEstimates",
  "FixedEffectCovarianceMethod", "FixedEffectCovarianceDiagnostics"
};
paPublicProperties = Join[paPublicProperties,
  {"ModelExpression", "ParameterSymbols", "ConditionalParameterValues",
   "SphericalConditionalModes", "LaplaceCurvature"}];

paProperty[a_Association, "Properties"] := paPublicProperties;
paProperty[a_Association, "Function"] := With[{aa = a},
  Function[Null, paPredict[aa, AssociationThread[aa["Variables"], {##}], False,
    "Population"], HoldAll]];
paProperty[a_Association, "BestFit"] := paProperty[a, "Function"];
paProperty[a_Association, property_String] := If[KeyExistsQ[a, property], a[property],
  Message[MixedEffectsModel::prop, property]; $Failed];

paPredictionAssociation[variables_List, point_Association] := Module[{value, rules = {}},
  Do[value = Lookup[point, variable,
      Lookup[point, SymbolName[Unevaluated[variable]], Missing["NotFound"]]];
    If[!MissingQ[value], AppendTo[rules, variable -> value]], {variable, variables}];
  Association[rules]
];
paPredictionAssociation[variables_List, values_List] /; Length[variables] == Length[values] :=
  AssociationThread[variables, values];
paPredictionAssociation[_, _] := $Failed;

paPointOffset[a_Association, point_Association] := Module[
  {spec = a["OffsetSpecification"], rules = Normal[point], value, row},
  row = Lookup[point, a["Variables"], Missing["NotAvailable"]];
  value = Which[spec === None || spec === Automatic, 0., paFiniteQ[spec], N[spec],
    Head[spec] === Function, Quiet[Check[spec[row, point],
      Quiet[Check[spec[point], $Failed]]]],
    ListQ[spec], 0., True, Quiet[Check[spec /. rules, $Failed]]];
  If[paFiniteQ[value], N[value], $Failed]
];

pnPredict[a_Association, rawPoint_, includeRandom_, newAction_] := Module[
  {point = paPredictionAssociation[a["Variables"], rawPoint], rules, offset,
   parameters = a["ParameterSymbols"], psi = N[a["Beta"]], structure,
   group, position, b, unseen = {}, value},
  If[point === $Failed, Message[MixedEffectsModel::point]; Return[$Failed]];
  rules = Normal[point]; offset = paPointOffset[a, point];
  If[offset === $Failed, Message[MixedEffectsModel::point]; Return[$Failed]];
  If[TrueQ[includeRandom],
    Do[
      group = Quiet[Check[structure["GroupExpression"] /. rules, $Failed]];
      position = If[group === $Failed, Missing["NotFound"],
        FirstPosition[structure["GroupLevels"], group, Missing["NotFound"]]];
      If[MissingQ[position], AppendTo[unseen, group],
        b = Part[a["ConditionalModes"], structure["ColumnRange"]][[
          (First[position] - 1) structure["TermsPerGroup"] +
            Range[structure["TermsPerGroup"]]]];
        psi[[structure["ParameterIndices"]]] += b],
      {structure, a["RandomStructures"]}]];
  If[unseen =!= {} && newAction === "Fail",
    Message[MixedEffectsModel::newgroup, First[unseen]]; Return[$Failed]];
  If[unseen =!= {} && !MemberQ[{"Population", Automatic}, newAction],
    Message[MixedEffectsModel::optx, NewGroupAction -> newAction]; Return[$Failed]];
  value = Quiet[Check[N[(a["ModelExpression"] /. rules /.
      Thread[parameters -> psi]) + offset], $Failed]];
  If[paFiniteQ[value], value, Message[MixedEffectsModel::point]; $Failed]
];

paPredict[a_Association, rawPoint_, includeRandom_, newAction_] := Module[
  {point = paPredictionAssociation[a["Variables"], rawPoint], rules, x, eta,
   offset, structure, group, position, terms, b, contribution, unseen = {}, mu},
  If[Lookup[a, "ModelType", ""] === "NonlinearMixedModel",
    Return[pnPredict[a, rawPoint, includeRandom, newAction]]];
  If[point === $Failed, Message[MixedEffectsModel::point]; Return[$Failed]];
  rules = Normal[point]; x = Quiet[Check[N[a["FixedTerms"] /. rules], $Failed]];
  offset = paPointOffset[a, point];
  If[x === $Failed || !paRealVectorQ[x] || offset === $Failed,
    Message[MixedEffectsModel::point]; Return[$Failed]];
  eta = N[x.a["Beta"] + offset];
  If[TrueQ[includeRandom],
    Do[group = Quiet[Check[structure["GroupExpression"] /. rules, $Failed]];
      position = If[group === $Failed, Missing["NotFound"],
        FirstPosition[structure["GroupLevels"], group, Missing["NotFound"]]];
      If[MissingQ[position], AppendTo[unseen, group],
        terms = Quiet[Check[N[structure["Terms"] /. rules], $Failed]];
        If[terms === $Failed || !paRealVectorQ[terms],
          Message[MixedEffectsModel::point]; Return[$Failed]];
        b = Part[a["ConditionalModes"], structure["ColumnRange"]][[
          (First[position] - 1) structure["TermsPerGroup"] +
            Range[structure["TermsPerGroup"]]]];
        eta += terms.b], {structure, a["RandomStructures"]}]];
  If[unseen =!= {} && newAction === "Fail",
    Message[MixedEffectsModel::newgroup, First[unseen]]; Return[$Failed]];
  If[unseen =!= {} && !MemberQ[{"Population", Automatic}, newAction],
    Message[MixedEffectsModel::optx, NewGroupAction -> newAction]; Return[$Failed]];
  If[a["ModelType"] === "GeneralizedLinearMixedModel",
    mu = a["FamilyDefinition"]["InverseLink"][eta];
    mu = First@geSafeMean[a["FamilyDefinition"], {mu}];
    paFamilyResponseMean[a["FamilyDefinition"], mu, a["Dispersion"], 1], eta]
];

paModelCall[a_Association, {properties : {__String}}] :=
  AssociationThread[properties, paProperty[a, #] & /@ properties];
paModelCall[a_Association, {property_String}] := paProperty[a, property];
paModelCall[a_Association, {point_Association, rules___Rule}] := Module[
  {settings = paOptionAssociation[MixedEffectsModel, {rules}]},
  If[settings === $Failed, $Failed, paPredict[a, point,
    settings[IncludeRandomEffects], settings[NewGroupAction]]]];
paModelCall[a_Association, {point_List, rules___Rule}] /;
    !AllTrue[point, StringQ] := Module[{settings = paOptionAssociation[MixedEffectsModel, {rules}]},
  If[settings === $Failed, $Failed, paPredict[a, point,
    settings[IncludeRandomEffects], settings[NewGroupAction]]]];
paModelCall[a_Association, {values__, rules__Rule}] /;
    FreeQ[{values}, _Rule | _RuleDelayed] := Module[
  {settings = paOptionAssociation[MixedEffectsModel, {rules}]},
  If[settings === $Failed, $Failed, paPredict[a, {values},
    settings[IncludeRandomEffects], settings[NewGroupAction]]]];
paModelCall[a_Association, arguments_List] /; FreeQ[arguments, _Rule | _RuleDelayed] :=
  paPredict[a, arguments, True, "Population"];
paModelCall[_, _] := (Message[MixedEffectsModel::point]; $Failed);

MixedEffectsModel[a_Association][arguments___] := paModelCall[a, {arguments}];

paFitSummaryBoxes[obj : MixedEffectsModel[a_Association], form_] :=
  BoxForm`ArrangeSummaryBox[MixedEffectsModel, obj,
    None,
    {BoxForm`SummaryItem[{"Type: ", Lookup[a, "ModelType", "Mixed model"]}],
     BoxForm`SummaryItem[{"Method: ", Lookup[a, "Method", ""]}],
     BoxForm`SummaryItem[{"Observations: ", Length@Lookup[a, "Response", {}]}]},
    {BoxForm`SummaryItem[{"Grouping factors: ", Length@Lookup[a, "GroupingVariables", {}]}],
     BoxForm`SummaryItem[{"Converged: ", TrueQ@Lookup[a, "Converged", False]}],
     BoxForm`SummaryItem[{"Singular fit: ", TrueQ@Lookup[a, "SingularFit", False]}]}, form];

MixedEffectsModel /: MakeBoxes[obj : MixedEffectsModel[_Association], form_] :=
  paFitSummaryBoxes[obj, form];

paParameterEntries[inference_Association] := inference["Entries"];

paMakeModel[data_Association] := MixedEffectsModel[Association[data]];

(* A random-effect covariance is reported as singular when a diagonal element
   of its relative Cholesky factor is at most this value.  This is the
   tolerance used by lme4::isSingular; a much smaller value leaves fits with
   a correlation of 1 - 10^-10 unflagged. *)
paSingularTolerance = 10.^-4;

paFitGaussian[data_, fixed_List, random_, variables_List, settings_Association] := Module[
  {prep, x, structures, z, theta0, sigma0, initialInfo, diagonal, evaluator, optimum,
   covarianceParameters, theta, sigma, lambda, residual, evaluation, beta, phi,
   offset, population, conditional, randomEffects, randomCovariances, randomSD,
   randomCor, level = settings[ConfidenceLevel], dfMethod, inference, entries,
   parameterCount, logLikelihood, singular, warnings = {}, convergence, modelSettings,
   residualParameterization, residualCount, residualRaw, finalSettings,
   residualEstimates, optimizationSettings, fallbackSettings,
   fallbackOptimum},
  paProgressNotify[settings, <|"Stage" -> "Preparing Gaussian model"|>];
  prep = gaussianPreprocessData[data, variables, <|
    "MissingDataMethod" -> settings[MissingDataMethod],
    "Weights" -> settings[Weights],
    "LinearOffsetFunction" -> settings[LinearOffsetFunction]|>];
  If[prep === $Failed, Message[MixedEffectsModelFit::data, variables]; Return[$Failed]];
  x = paEvaluateFixedDesign[fixed, prep["Rules"]];
  structures = paBuildRandomStructures[random, prep["Rules"]];
  If[x === $Failed || structures === $Failed,
    Message[MixedEffectsModelFit::spec, variables]; Return[$Failed]];
  If[MatrixRank[x] < Length[fixed], Message[MixedEffectsModelFit::rank]; Return[$Failed]];
  z = paSparseColumnJoin[Lookup[structures, "DesignMatrix"]];
  initialInfo = paGaussianInitial[x, prep["AdjustedResponse"], structures];
  If[initialInfo === $Failed,
    theta0 = paInitialTheta[structures, .5];
    sigma0 = Max[10.^-4, StandardDeviation[prep["AdjustedResponse"]]/2.],
    theta0 = initialInfo["Theta"]; sigma0 = initialInfo["Sigma"]];
  residualParameterization = paResidualParameterization[settings, prep, structures];
  residualCount = Length[residualParameterization["Plan"]];
  If[!paFiniteQ[sigma0] || sigma0 <= 0., sigma0 = 1.];
  diagonal = paThetaDiagonalPositions[structures];
  evaluator[pars_?VectorQ] := Module[{th, nuisance, localSettings,
      sig = Exp[Last[pars]], lam, res},
    th = Take[pars, Length[theta0]];
    nuisance = If[residualCount == 0, {},
      Take[pars, {Length[theta0] + 1, Length[theta0] + residualCount}]];
    localSettings = paDecodeResidualSettings[residualParameterization, nuisance];
    If[localSettings === $Failed, Return[$Failed]];
    lam = paBuildLambda[th, structures];
    res = paBuildResidualBlocks[localSettings, prep, sig, structures];
    If[MemberQ[{lam, res}, $Failed], Return[$Failed]];
    gaussianWhitenedObjective[x, prep["AdjustedResponse"], z, lam, res,
      settings[Method] === "REML", False]];
  optimizationSettings = If[settings[OptimizationMethod] === Automatic,
    Join[settings, <|OptimizationMethod -> "QuasiNewton"|>], settings];
  optimum = paNumericalOptimize[evaluator,
    Join[theta0, residualParameterization["Initial"], {Log[sigma0]}],
    diagonal, optimizationSettings];
  If[settings[OptimizationMethod] === Automatic &&
      (optimum === $Failed || !TrueQ[optimum["Converged"]]),
    paProgressNotify[settings, <|"Stage" -> "Refining with simplex fallback"|>];
    fallbackSettings = Join[settings, <|OptimizationMethod -> "NelderMead"|>];
    fallbackOptimum = paNumericalOptimize[evaluator,
      If[AssociationQ[optimum], optimum["Parameters"],
        Join[theta0, residualParameterization["Initial"], {Log[sigma0]}]],
      diagonal, fallbackSettings];
    If[AssociationQ[fallbackOptimum] &&
        (optimum === $Failed || TrueQ[fallbackOptimum["Converged"]] ||
          fallbackOptimum["Objective"] < optimum["Objective"]),
      optimum = fallbackOptimum]];
  If[optimum === $Failed, Message[MixedEffectsModelFit::opt]; Return[$Failed]];
  covarianceParameters = optimum["Parameters"];
  theta = Take[covarianceParameters, Length[theta0]];
  residualRaw = If[residualCount == 0, {}, Take[covarianceParameters,
    {Length[theta0] + 1, Length[theta0] + residualCount}]];
  finalSettings = paDecodeResidualSettings[residualParameterization, residualRaw];
  sigma = Exp[Last[covarianceParameters]]; lambda = paBuildLambda[theta, structures];
  residual = paBuildResidualBlocks[finalSettings, prep, sigma, structures];
  evaluation = gaussianWhitenedObjective[x, prep["AdjustedResponse"], z, lambda,
    residual, settings[Method] === "REML", True];
  If[!AssociationQ[evaluation], Message[MixedEffectsModelFit::opt]; Return[$Failed]];
  beta = evaluation["Beta"]; phi = evaluation["FixedEffectCovariance"];
  offset = prep["Offsets"]; population = N[x.beta + offset];
  conditional = N[population + z.evaluation["ConditionalModes"]];
  randomEffects = paRandomEffectAssociations[evaluation["ConditionalModes"], structures];
  randomCovariances = paRandomCovariances[theta, structures, sigma];
  randomSD = Map[Sqrt[Clip[Diagonal[#], {0., Infinity}]] &, randomCovariances];
  randomCor = Map[paSafeCorrelation, randomCovariances];
  dfMethod = settings[DegreesOfFreedomMethod];
  If[!MemberQ[{"Normal", "Satterthwaite", "KenwardRoger"}, dfMethod],
    Message[MixedEffectsModelFit::infer, dfMethod]; dfMethod = "Normal"];
  modelSettings = Join[finalSettings, <|"FixedTerms" -> fixed,
    "PreprocessedData" -> prep, "ThetaCount" -> Length[theta0],
    "ResidualParameterization" -> residualParameterization|>];
  paProgressNotify[settings, <|"Stage" -> "Computing fixed-effect inference"|>];
  inference = paGaussianInference[dfMethod, beta, phi, x, z, optimum,
    structures, modelSettings, evaluator, level];
  entries = paParameterEntries[inference];
  If[inference["Method"] =!= dfMethod && dfMethod =!= "Normal",
    AppendTo[warnings, "Requested small-sample inference fell back for this fit."]];
  singular = AnyTrue[diagonal, covarianceParameters[[#]] <= paSingularTolerance &];
  convergence = KeyTake[optimum, {"Converged", "ProjectedGradientNorm",
    "ScaledProjectedGradientNorm", "ProjectedGradient", "Gradient",
    "GradientError", "ScaledGradientError", "GradientStepSizes",
    "GradientReliable", "StationarityThreshold", "EvaluationCount",
    "StartsAttempted", "StartsSucceeded", "ConvergenceTolerance",
    "OptimizerMethod"}];
  If[!TrueQ[optimum["Converged"]], AppendTo[warnings,
    "The optimizer returned a finite estimate but the projected-gradient convergence criterion was not met."]];
  If[singular, AppendTo[warnings, "One or more random-effect dimensions are on the zero-variance boundary."]];
  If[TrueQ@Lookup[evaluation["Diagnostics"], "DenseResidualBlockWarning", False],
    AppendTo[warnings, "At least one residual-correlation block contains more than 256 observations and is evaluated with dense block linear algebra."]];
  logLikelihood = evaluation["LogLikelihood"];
  parameterCount = Length[beta] + Length[theta] + residualCount + 1;
  residualEstimates = Association@Table[
    residualParameterization["Names"][[i]] ->
      If[residualParameterization["Plan"][[i, "Target"]] === "Correlation",
        Extract[finalSettings[ResidualCorrelation],
          residualParameterization["Plan"][[i, "Path"]]],
        Extract[finalSettings[VarianceFunction],
          residualParameterization["Plan"][[i, "Path"]]]],
    {i, residualCount}];
  paMakeModel[<|
    "ModelType" -> "LinearMixedModel", "Method" -> settings[Method],
    "Approximation" -> "ExactGaussian", "Data" -> prep["Rows"],
    "Variables" -> variables, "Response" -> prep["Response"],
    "IncludedRowIndices" -> prep["KeptRowIndices"],
    "ExcludedRowIndices" -> prep["DroppedRowIndices"],
    "MissingDataMethod" -> prep["MissingDataMethod"], "FixedTerms" -> fixed,
    "RandomTerms" -> (Lookup[structures, "Terms"]),
    "GroupingVariables" -> (Lookup[structures, "GroupExpression"]),
    "GroupingFactors" -> (Lookup[structures, "GroupExpression"]),
    "GroupLevels" -> AssociationThread[Lookup[structures, "Label"], Lookup[structures, "GroupLevels"]],
    "GroupLevelsByFactor" -> AssociationThread[Lookup[structures, "Label"], Lookup[structures, "GroupLevels"]],
    "Beta" -> beta, "FixedEffects" -> AssociationThread[paTermLabel /@ fixed, beta],
    "BestFitParameters" -> Thread[(paTermLabel /@ fixed) -> beta],
    "FixedEffectTable" -> entries, "ParameterTable" -> entries,
    "ParameterTableEntries" -> entries, "FixedEffectCovariance" -> phi,
    "FixedEffectCovarianceMethod" -> "ExactGaussianMarginal",
    "FixedEffectCovarianceDiagnostics" -> evaluation["Diagnostics"],
    "FixedEffectCorrelationMatrix" -> paSafeCorrelation[phi], "CovarianceMatrix" -> phi,
    "RandomEffects" -> randomEffects, "RandomEffectsByFactor" -> randomEffects,
    "RandomEffectCovarianceMatrices" -> randomCovariances,
    "RandomEffectCovariances" -> randomCovariances,
    "RandomEffectStandardDeviations" -> randomSD,
    "RandomEffectCorrelationMatrices" -> randomCor,
    "VarianceComponents" -> Join[randomCovariances, <|"Residual" -> sigma^2|>],
    "ResidualVariance" -> sigma^2, "ResidualStandardDeviation" -> sigma,
    "ResidualCorrelation" -> finalSettings[ResidualCorrelation],
    "VarianceFunction" -> finalSettings[VarianceFunction],
    "ResidualParameterEstimates" -> residualEstimates,
    "Dispersion" -> sigma^2, "Family" -> "Gaussian", "LinkFunction" -> "Identity",
    "FamilyParameters" -> <||>,
    "Weights" -> prep["Weights"], "Offsets" -> offset,
    "Trials" -> ConstantArray[1, Length[prep["Response"]]],
    "DesignMatrix" -> x, "FixedEffectsDesignMatrix" -> x,
    "RandomEffectsDesignMatrix" -> z, "PopulationPredictedResponse" -> population,
    "FixedEffectPredictedResponse" -> population,
    "ConditionalPredictedResponse" -> conditional, "PredictedResponse" -> conditional,
    "FittedResponse" -> conditional, "MarginalPredictedResponse" -> population,
    "MarginalResiduals" -> prep["Response"] - population,
    "ConditionalResiduals" -> prep["Response"] - conditional,
    "Residuals" -> prep["Response"] - conditional,
    "PearsonResiduals" -> (prep["Response"] - conditional)/sigma,
    "DevianceResiduals" -> Sign[prep["Response"] - conditional] Abs[(prep["Response"] - conditional)/sigma],
    "LinearPredictor" -> conditional, "LogLikelihood" -> logLikelihood,
    "Deviance" -> -2. logLikelihood, "AIC" -> -2. logLikelihood + 2. parameterCount,
    "BIC" -> -2. logLikelihood + Log[Length[prep["Response"]]] parameterCount,
    "DegreesOfFreedomMethod" -> inference["Method"],
    "LikelihoodApproximation" -> "ExactGaussian",
    "OptimizationResult" -> KeyDrop[optimum, {"RawResult"}],
    "ConvergenceReport" -> convergence, "Converged" -> TrueQ[optimum["Converged"]],
    "SingularFit" -> singular, "Warnings" -> warnings,
    "BasisFunctions" -> fixed, "ConditionalModes" -> evaluation["ConditionalModes"],
    "RandomStructures" -> structures, "OffsetSpecification" -> settings[LinearOffsetFunction],
    "FamilyDefinition" -> geResolveFamily["Gaussian"]|>]
];

paSubsetPreprocess[prep_Association, positions_List] := Module[{kept, originalKept},
  originalKept = prep["KeptRowIndices"]; kept = originalKept[[positions]];
  Join[prep, <|"Rows" -> prep["Rows"][[positions]],
    "Rules" -> prep["Rules"][[positions]], "Predictors" -> prep["Predictors"][[positions]],
    "Response" -> prep["Response"][[positions]],
    "AdjustedResponse" -> prep["AdjustedResponse"][[positions]],
    "Weights" -> prep["Weights"][[positions]], "SqrtWeights" -> prep["SqrtWeights"][[positions]],
    "Offsets" -> prep["Offsets"][[positions]], "KeptRowIndices" -> kept,
    "DroppedRowIndices" -> Union[prep["DroppedRowIndices"], Complement[originalKept, kept]]|>]
];

paResolveTrials[spec_, data_, variables_, prep_, method_] := Module[
  {rows = Normal[data], rules, raw, selected, valid, keep},
  rules = Thread[variables -> #[[;; -2]]] & /@ rows;
  raw = geResolveRowValues[spec, rows, rules, 1.]; If[raw === $Failed, Return[$Failed]];
  selected = raw[[prep["KeptRowIndices"]]];
  valid = Map[paFiniteQ[#] && # >= 1. && Abs[# - Round[#]] < 10.^-10 &, selected];
  If[And @@ valid, Return[{prep, Round[selected]}]];
  If[MemberQ[{"Fail", "Error", None}, method], Return[$Failed]];
  keep = Flatten@Position[valid, True]; If[keep === {}, Return[$Failed]];
  {paSubsetPreprocess[prep, keep], Round[selected[[keep]]]}
];

paGeneralizedInitialBeta[x_, y_, family_, trials_] := Module[{mean, eta},
  mean = Mean[geResponseMean[family, y, trials]];
  mean = First@geSafeMean[family, {mean}];
  eta = Quiet[Check[family["Link"][mean], 0.]];
  Quiet[Check[LeastSquares[x, ConstantArray[N[eta], Length[y]]],
    ConstantArray[0., Length[First[x]]]]]
];

(* An engine-ready Association is the extension point for overriding a core
   response-family definition (including a custom differentiable link).  The
   density dispatcher still deliberately validates the five supported family
   names, so an unknown density is never accepted and then silently treated as
   one of the built-ins. *)
paResolvePublicFamily[spec_Association, link_] := Module[
  {required, linkDefinition, advanced, resolvedCore},
  required = {"Family", "VarianceFunction", "MeanDomainQ",
    "NegativeLogDensityFirstDerivative", "NegativeLogDensitySecondDerivative",
    "DispersionEstimated", "InverseLink", "InverseLinkDerivative",
    "InverseLinkSecondDerivative", "Link", "Name"};
  (* An Association returned by MixedEffectsFamily for a core family is
     already resolved: its "Link" entry is a function, not a link name, and
     must not be handed to the advanced-family resolver as a specification. *)
  resolvedCore = AllTrue[required, KeyExistsQ[spec, #] &] &&
    !KeyExistsQ[spec, "LogDensityFunction"];
  If[!resolvedCore && NameQ["MMAMixedEffects`Private`afResolveAdvancedFamily"],
    advanced = afResolveAdvancedFamily[spec, link];
    If[!FailureQ[advanced], Return[advanced]];
    If[!MatchQ[advanced, Failure["UnknownFamily", _Association]],
      Return[advanced]]];
  If[!AllTrue[required, KeyExistsQ[spec, #] &],
    Return[Failure["InvalidCustomFamily", <|"MissingKeys" ->
      Select[required, !KeyExistsQ[spec, #] &]|>]]];
  If[link === Automatic, spec,
    linkDefinition = geLinkDefinition[link];
    If[FailureQ[linkDefinition], linkDefinition,
      Join[spec, KeyTake[linkDefinition, {"Name", "Link", "LinkDerivative",
        "InverseLink", "InverseLinkDerivative", "InverseLinkSecondDerivative"}]]]]
];
paResolvePublicFamily[spec_, link_] := Module[{core, advanced},
  core = geResolveFamily[spec, link]; If[!FailureQ[core], Return[core]];
  If[NameQ["MMAMixedEffects`Private`afResolveAdvancedFamily"],
    advanced = afResolveAdvancedFamily[spec, link];
    If[!FailureQ[advanced], Return[advanced]];
    If[!MatchQ[advanced, Failure["UnknownFamily", _Association]],
      Return[advanced]]];
  core
];

MixedEffectsFamily[] := Join[geFamilyNames[], afAdvancedFamilyNames[]];
MixedEffectsFamily[spec_, rules___Rule] := Module[
  {settings = paOptionAssociation[MixedEffectsFamily, {rules}]},
  If[settings === $Failed, $Failed,
    paResolvePublicFamily[spec, settings[LinkFunction]]]
];
ZeroInflatedFamily[base_, probability_: .1] := afZeroInflatedFamily[base, probability];
HurdleFamily[base_, probability_: .1] := afHurdleFamily[base, probability];

paMarginalMeans[fixedEta_List, z_, lambda_, family_Association, dispersion_,
    trials_List, order_Integer : 15] := Module[
  {nodes, weights, randomDesign, variances, responseMean},
  {nodes, weights} = geHermiteRule[order];
  responseMean[eta_, trial_] := paFamilyResponseMean[family,
    First@geSafeMean[family, {family["InverseLink"][eta]}], dispersion, trial];
  randomDesign = SparseArray[z].SparseArray[lambda];
  (* Sparse matrix-vector multiplication computes row sums without the dense
     random-design expansion (Total[..., {2}] would collapse both levels). *)
  variances = Normal[(randomDesign^2).
    ConstantArray[1., Last[Dimensions[randomDesign]]]];
  MapThread[Function[{eta, variance, trial}, If[variance <= 10.^-14,
      responseMean[eta, trial],
      Total[weights Map[Function[node,
        responseMean[eta + Sqrt[2. variance] node, trial]], nodes]]/Sqrt[Pi]]],
    {N[fixedEta], N[variances], trials}]
];

paFamilyResponseMean[family_Association, baseMean_, dispersion_, trials_: 1] :=
  If[KeyExistsQ[family, "MeanFunction"],
    family["MeanFunction"][baseMean, geFamilyParameters[family, dispersion], trials],
    baseMean];

paFitGeneralized[data_, fixed_List, random_, variables_List, settings_Association] := Module[
  {prep, trialResult, trials, x, structures, z, familySpec, family, approximation,
   beta0, theta0, dispersionEstimated, phi0, initial, diagonal, evaluator,
   optimum, pars, beta, theta, dispersion, lambda, mode, nll, comp, eta, mu,
   phiBeta, information, randomEffects, randomCovariances, randomSD, randomCor,
   level = settings[ConfidenceLevel], entries, parameterCount, singular,
   convergence, warnings = {}, residualResponse, residualPearson, residualDeviance,
   populationBaseMean, populationMean, conditionalMean, marginalMean,
   familyOptions, conditionalOptions, logLikelihood, marginalCovarianceResult,
   fixedCovarianceMethod, fixedCovarianceDiagnostics, fittedParameters,
   optimizationSettings, fallbackSettings, fallbackOptimum,
   quadratureFailure = None},
  paProgressNotify[settings, <|"Stage" -> "Preparing generalized model"|>];
  prep = gaussianPreprocessData[data, variables, <|
    "MissingDataMethod" -> settings[MissingDataMethod], "Weights" -> settings[Weights],
    "LinearOffsetFunction" -> settings[LinearOffsetFunction]|>];
  If[prep === $Failed, Message[GeneralizedMixedEffectsModelFit::data, variables]; Return[$Failed]];
  trialResult = paResolveTrials[settings[Trials], data, variables, prep, settings[MissingDataMethod]];
  If[trialResult === $Failed, Message[GeneralizedMixedEffectsModelFit::family]; Return[$Failed]];
  {prep, trials} = trialResult;
  x = paEvaluateFixedDesign[fixed, prep["Rules"]];
  structures = paBuildRandomStructures[random, prep["Rules"]];
  If[x === $Failed || structures === $Failed,
    Message[GeneralizedMixedEffectsModelFit::spec, variables]; Return[$Failed]];
  If[MatrixRank[x] < Length[fixed], Message[GeneralizedMixedEffectsModelFit::rank]; Return[$Failed]];
  z = paSparseColumnJoin[Lookup[structures, "DesignMatrix"]];
  familySpec = Replace[settings[ExponentialFamily], Automatic -> "Gaussian"];
  family = paResolvePublicFamily[familySpec, settings[LinkFunction]];
  If[FailureQ[family] || !geValidateResponse[family, prep["Response"], trials],
    Message[GeneralizedMixedEffectsModelFit::family]; Return[$Failed]];
  approximation = settings[LikelihoodApproximation];
  If[!MemberQ[{"Laplace", "AdaptiveGaussHermite"}, approximation],
    Message[GeneralizedMixedEffectsModelFit::approx, approximation]; Return[$Failed]];
  beta0 = paGeneralizedInitialBeta[x, prep["Response"], family, trials];
  theta0 = paInitialTheta[structures, .3];
  dispersionEstimated = TrueQ[family["DispersionEstimated"] &&
    settings[DispersionParameter] === Automatic];
  phi0 = If[settings[DispersionParameter] === Automatic, 1., N[settings[DispersionParameter]]];
  If[!paFiniteQ[phi0] || phi0 <= 0., Message[GeneralizedMixedEffectsModelFit::family]; Return[$Failed]];
  initial = Join[beta0, theta0, If[dispersionEstimated, {Log[phi0]}, {}]];
  diagonal = Length[beta0] + paThetaDiagonalPositions[structures];
  conditionalOptions = Sequence[Weights -> prep["Weights"],
    LinearOffsetFunction -> prep["Offsets"], "Observations" -> prep["Rows"],
    "Trials" -> trials, "Dispersion" -> phi0];
  evaluator[p_?VectorQ] := Module[{be, th, ph, lam, localMode, value, opts},
    be = p[[;; Length[beta0]]];
    th = p[[Length[beta0] + 1 ;; Length[beta0] + Length[theta0]]];
    ph = If[dispersionEstimated, Exp[Last[p]], phi0];
    lam = paBuildLambda[th, structures]; If[lam === $Failed, Return[$Failed]];
    localMode = geConditionalMode[be, ConstantArray[0., Last[Dimensions[lam]]],
      prep["Response"], x, z, lam, family, Weights -> prep["Weights"],
      LinearOffsetFunction -> prep["Offsets"], "Observations" -> prep["Rows"],
      "Trials" -> trials, "Dispersion" -> ph,
      MaxIterations -> settings[InnerMaxIterations],
      "Tolerance" -> settings[ConvergenceTolerance]];
    If[FailureQ[localMode] || !TrueQ[localMode["Converged"]], Return[$Failed]];
    value = If[approximation === "Laplace",
      geLaplaceMarginalNLL[be, localMode["Mode"], prep["Response"], x, z, lam,
        family, Weights -> prep["Weights"], LinearOffsetFunction -> prep["Offsets"],
        "Observations" -> prep["Rows"], "Trials" -> trials, "Dispersion" -> ph],
      geAdaptiveGaussHermiteMarginalNLL[be, localMode["Mode"], prep["Response"],
        x, z, lam, family, Weights -> prep["Weights"],
        LinearOffsetFunction -> prep["Offsets"], "Observations" -> prep["Rows"],
        "Trials" -> trials, "Dispersion" -> ph,
        "QuadratureOrder" -> settings[QuadratureOrder],
        "MaxQuadraturePoints" -> settings[MaxQuadraturePoints],
        "ComponentFactorization" -> True]];
    If[paQuadratureGridFailureQ[value], quadratureFailure = value];
    If[FailureQ[value] || !paFiniteQ[value], $Failed,
      <|"NegativeLogLikelihood" -> N[value], "Mode" -> localMode,
        "Lambda" -> lam, "Dispersion" -> ph|>]
  ];
  (* The generalized marginal objective is smooth in its interior.  A
     quasi-Newton search uses substantially fewer expensive conditional-mode
     and quadrature evaluations than simplex search on the validated GLMM
     reference suite.  Explicit OptimizationMethod settings still take
     precedence; Gaussian and nonlinear defaults remain unchanged. *)
  If[approximation =!= "Laplace", evaluator[initial];
    If[quadratureFailure =!= None,
      paQuadratureGridMessage[GeneralizedMixedEffectsModelFit, quadratureFailure, settings];
      Return[$Failed]]];
  optimizationSettings = If[settings[OptimizationMethod] === Automatic,
    Join[settings, <|OptimizationMethod -> "QuasiNewton"|>], settings];
  optimum = paNumericalOptimize[evaluator, initial, diagonal, optimizationSettings];
  If[settings[OptimizationMethod] === Automatic &&
      (optimum === $Failed || !TrueQ[optimum["Converged"]]),
    paProgressNotify[settings, <|"Stage" -> "Refining with simplex fallback"|>];
    fallbackSettings = Join[settings, <|OptimizationMethod -> "NelderMead"|>];
    fallbackOptimum = paNumericalOptimize[evaluator,
      If[AssociationQ[optimum], optimum["Parameters"], initial], diagonal,
      fallbackSettings];
    If[AssociationQ[fallbackOptimum] &&
        (optimum === $Failed || TrueQ[fallbackOptimum["Converged"]] ||
          fallbackOptimum["Objective"] < optimum["Objective"]),
      optimum = fallbackOptimum]];
  If[quadratureFailure =!= None,
    paQuadratureGridMessage[GeneralizedMixedEffectsModelFit, quadratureFailure, settings];
    Return[$Failed]];
  If[optimum === $Failed, Message[GeneralizedMixedEffectsModelFit::opt]; Return[$Failed]];
  pars = optimum["Parameters"]; beta = pars[[;; Length[beta0]]];
  theta = pars[[Length[beta0] + 1 ;; Length[beta0] + Length[theta0]]];
  dispersion = If[dispersionEstimated, Exp[Last[pars]], phi0];
  lambda = paBuildLambda[theta, structures];
  mode = geConditionalMode[beta, ConstantArray[0., Last[Dimensions[lambda]]],
    prep["Response"], x, z, lambda, family, Weights -> prep["Weights"],
    LinearOffsetFunction -> prep["Offsets"], "Observations" -> prep["Rows"],
    "Trials" -> trials, "Dispersion" -> dispersion,
    MaxIterations -> settings[InnerMaxIterations], "Tolerance" -> settings[ConvergenceTolerance]];
  If[FailureQ[mode], Message[GeneralizedMixedEffectsModelFit::opt]; Return[$Failed]];
  comp = mode; eta = comp["LinearPredictor"]; mu = comp["Mean"];
  paProgressNotify[settings, <|"Stage" -> "Computing marginal covariance"|>];
  marginalCovarianceResult = paMarginalFixedCovariance[evaluator, pars,
    Length[beta], diagonal];
  If[FailureQ[marginalCovarianceResult],
    information = Transpose[x].DiagonalMatrix[Clip[
      prep["Weights"] comp["SecondEta"], {10.^-9, Infinity}]].x;
    phiBeta = Quiet[Check[Inverse[information], PseudoInverse[information]]];
    fixedCovarianceMethod = "ConditionalCurvatureFallback";
    fixedCovarianceDiagnostics = marginalCovarianceResult;
    AppendTo[warnings, "Marginal-objective Hessian covariance was unavailable; conditional curvature was used."],
    phiBeta = marginalCovarianceResult["Covariance"];
    fixedCovarianceMethod = "MarginalObjectiveHessian";
    fixedCovarianceDiagnostics = KeyDrop[marginalCovarianceResult,
      {"Covariance", "FullActiveCovariance", "Hessian"}]];
  fittedParameters = geFamilyParameters[family, dispersion];
  If[KeyExistsQ[family, "ParameterizedVarianceFunction"],
    family = With[{original = family, parameters = fittedParameters},
      Join[original, <|"Parameters" -> parameters,
        "VarianceFunction" -> Function[{mean},
          original["ParameterizedVarianceFunction"][mean, parameters, 1]]|>]]];
  randomEffects = paRandomEffectAssociations[Normal[lambda.comp["Mode"]], structures];
  randomCovariances = paRandomCovariances[theta, structures, 1.];
  randomSD = Map[Sqrt[Clip[Diagonal[#], {0., Infinity}]] &, randomCovariances];
  randomCor = Map[paSafeCorrelation, randomCovariances];
  entries = paNormalInference[beta, phiBeta, paTermLabel /@ fixed, level];
  residualResponse = geResiduals[prep["Response"], mu, eta, family, "Response",
    Weights -> prep["Weights"], "Trials" -> trials, "Dispersion" -> dispersion];
  residualPearson = geResiduals[prep["Response"], mu, eta, family, "Pearson",
    Weights -> prep["Weights"], "Trials" -> trials, "Dispersion" -> dispersion];
  residualDeviance = geResiduals[prep["Response"], mu, eta, family, "Deviance",
    Weights -> prep["Weights"], "Trials" -> trials, "Dispersion" -> dispersion];
  conditionalMean = geModeledResponseMeanValues[family, mu, dispersion, trials];
  populationBaseMean = geInverseLinkValues[family, x.beta + prep["Offsets"]];
  populationMean = geModeledResponseMeanValues[family, populationBaseMean,
    dispersion, trials];
  marginalMean = paMarginalMeans[x.beta + prep["Offsets"], z, lambda, family,
    dispersion, trials];
  paProgressNotify[settings, <|"Stage" -> "Finalizing diagnostics"|>];
  singular = AnyTrue[paThetaDiagonalPositions[structures], theta[[#]] <= paSingularTolerance &];
  convergence = Join[KeyTake[optimum, {"Converged", "ProjectedGradientNorm",
      "ScaledProjectedGradientNorm", "ProjectedGradient", "Gradient",
      "GradientError", "ScaledGradientError", "GradientStepSizes",
      "GradientReliable", "StationarityThreshold", "EvaluationCount",
      "StartsAttempted", "StartsSucceeded", "ConvergenceTolerance",
      "OptimizerMethod"}],
    <|"ConditionalModeConverged" -> TrueQ[mode["Converged"]],
      "ConditionalModeConvergenceLevel" -> Lookup[mode, "ConvergenceLevel", "Unknown"],
      "ConditionalModeIterations" -> mode["Iterations"],
      "ConditionalModeGradientNorm" -> Lookup[mode, "GradientNorm", Missing["Unavailable"]]|>];
  If[!TrueQ[optimum["Converged"]], AppendTo[warnings,
    "The optimizer returned a finite estimate but the projected-gradient convergence criterion was not met."]];
  If[!TrueQ[mode["Converged"]], AppendTo[warnings, "The final conditional mode did not converge."]];
  If[Lookup[mode, "ConvergenceLevel", ""] === "Relaxed", AppendTo[warnings,
    "The final conditional mode met the relaxed fallback tolerance but not the requested tolerance."]];
  If[singular, AppendTo[warnings, "One or more random-effect dimensions are on the zero-variance boundary."]];
  nll = optimum["Objective"]; logLikelihood = -nll;
  parameterCount = Length[beta] + Length[theta] + Boole[dispersionEstimated];
  paMakeModel[<|
    "ModelType" -> "GeneralizedLinearMixedModel", "Method" -> approximation,
    "Approximation" -> approximation, "Data" -> prep["Rows"],
    "Variables" -> variables, "Response" -> prep["Response"],
    "IncludedRowIndices" -> prep["KeptRowIndices"],
    "ExcludedRowIndices" -> prep["DroppedRowIndices"],
    "MissingDataMethod" -> prep["MissingDataMethod"], "FixedTerms" -> fixed,
    "RandomTerms" -> Lookup[structures, "Terms"],
    "GroupingVariables" -> Lookup[structures, "GroupExpression"],
    "GroupingFactors" -> Lookup[structures, "GroupExpression"],
    "GroupLevels" -> AssociationThread[Lookup[structures, "Label"], Lookup[structures, "GroupLevels"]],
    "GroupLevelsByFactor" -> AssociationThread[Lookup[structures, "Label"], Lookup[structures, "GroupLevels"]],
    "Beta" -> beta, "FixedEffects" -> AssociationThread[paTermLabel /@ fixed, beta],
    "BestFitParameters" -> Thread[(paTermLabel /@ fixed) -> beta],
    "FixedEffectTable" -> entries, "ParameterTable" -> entries,
    "ParameterTableEntries" -> entries, "FixedEffectCovariance" -> phiBeta,
    "FixedEffectCovarianceMethod" -> fixedCovarianceMethod,
    "FixedEffectCovarianceDiagnostics" -> fixedCovarianceDiagnostics,
    "FixedEffectCorrelationMatrix" -> paSafeCorrelation[phiBeta], "CovarianceMatrix" -> phiBeta,
    "RandomEffects" -> randomEffects, "RandomEffectsByFactor" -> randomEffects,
    "RandomEffectCovarianceMatrices" -> randomCovariances,
    "RandomEffectCovariances" -> randomCovariances,
    "RandomEffectStandardDeviations" -> randomSD,
    "RandomEffectCorrelationMatrices" -> randomCor,
    "VarianceComponents" -> Join[randomCovariances, <|"Dispersion" -> dispersion|>],
    "ResidualVariance" -> If[family["Family"] === "Gaussian", dispersion, Missing["NotApplicable"]],
    "ResidualStandardDeviation" -> If[family["Family"] === "Gaussian", Sqrt[dispersion], Missing["NotApplicable"]],
    "Dispersion" -> dispersion, "Family" -> family["Family"],
    "FamilyParameters" -> fittedParameters,
    "LinkFunction" -> family["Name"], "Weights" -> prep["Weights"],
    "Offsets" -> prep["Offsets"], "Trials" -> trials, "DesignMatrix" -> x,
    "FixedEffectsDesignMatrix" -> x, "RandomEffectsDesignMatrix" -> z,
    "PopulationPredictedResponse" -> populationMean,
    "FixedEffectPredictedResponse" -> populationMean,
    "ConditionalPredictedResponse" -> conditionalMean,
    "PredictedResponse" -> conditionalMean,
    "FittedResponse" -> conditionalMean,
    "MarginalPredictedResponse" -> marginalMean,
    "MarginalResiduals" -> geResponseMean[family, prep["Response"], trials] -
      marginalMean,
    "ConditionalResiduals" -> residualResponse, "Residuals" -> residualResponse,
    "PearsonResiduals" -> residualPearson, "DevianceResiduals" -> residualDeviance,
    "LinearPredictor" -> eta, "LogLikelihood" -> logLikelihood,
    "Deviance" -> 2. nll, "AIC" -> 2. nll + 2. parameterCount,
    "BIC" -> 2. nll + Log[Length[prep["Response"]]] parameterCount,
    "DegreesOfFreedomMethod" -> "Normal", "LikelihoodApproximation" -> approximation,
    "OptimizationResult" -> KeyDrop[optimum, {"RawResult"}],
    "ConvergenceReport" -> convergence,
    "Converged" -> TrueQ[optimum["Converged"] && mode["Converged"]],
    "SingularFit" -> singular, "Warnings" -> warnings, "BasisFunctions" -> fixed,
    "ConditionalModes" -> Normal[lambda.comp["Mode"]],
    "SphericalConditionalModes" -> comp["Mode"], "RandomStructures" -> structures,
    "OffsetSpecification" -> settings[LinearOffsetFunction],
  "FamilyDefinition" -> family|>]
];

pnNormalizeStarts[starts_] := Module[{rules},
  rules = Replace[starts, {parameter_Symbol, value_?paFiniteQ} :> (parameter -> N[value]), {1}];
  If[!ListQ[rules] || rules === {} ||
      !AllTrue[rules, MatchQ[#, HoldPattern[Rule[_Symbol, _?paFiniteQ]]] &] ||
      !DuplicateFreeQ[First /@ rules], $Failed, N[Last /@ rules]; rules]
];

pnBuildStructures[spec_, rules_List, parameters_List] := Module[
  {specs = paNormalizeRandomSpecifications[spec], labels, seen = <||>,
   structures, column = 1, theta = 1},
  If[!AllTrue[specs, ListQ[#] && Length[#] == 2 && ListQ[First[#]] &&
      First[#] =!= {} &], Return[$Failed]];
  labels = paTermLabel /@ specs[[All, 2]];
  labels = Table[seen[labels[[i]]] = Lookup[seen, labels[[i]], 0] + 1;
    If[Count[labels, labels[[i]]] == 1, labels[[i]],
      labels[[i]] <> " #" <> ToString[seen[labels[[i]]]]], {i, Length[labels]}];
  structures = MapThread[Function[{entry, label}, Module[
      {terms = Flatten[{entry[[1]]}], indices, groups, levels, groupIndex,
       q, thetaCount, out},
      If[!AllTrue[terms, Head[#] === Symbol && MemberQ[parameters, #] &] ||
          !DuplicateFreeQ[terms], Return[$Failed]];
      indices = (First@FirstPosition[parameters, #]) & /@ terms;
      groups = Quiet[Check[(entry[[2]] /. #) & /@ rules, $Failed]];
      If[groups === $Failed || AnyTrue[groups, MatchQ[#, _Missing] &], Return[$Failed]];
      levels = DeleteDuplicates[groups];
      groupIndex = (First@FirstPosition[levels, #]) & /@ groups;
      q = Length[terms]; thetaCount = q (q + 1)/2;
      out = <|"Label" -> label, "Terms" -> terms,
        "TermLabels" -> (paTermLabel /@ terms), "ParameterIndices" -> indices,
        "GroupExpression" -> entry[[2]], "GroupsForRows" -> groups,
        "GroupLevels" -> levels, "GroupIndex" -> groupIndex,
        "GroupCount" -> Length[levels], "TermsPerGroup" -> q,
        "ColumnRange" -> Range[column, column + Length[levels] q - 1],
        "ThetaRange" -> Range[theta, theta + thetaCount - 1]|>;
      column += Length[levels] q; theta += thetaCount; out
    ]], {specs, labels}];
  If[MemberQ[structures, $Failed], $Failed, structures]
];

pnInitialTheta[structures_List, beta_List] := Flatten@Table[
  With[{q = structure["TermsPerGroup"], indices = structure["ParameterIndices"]},
    Flatten@Table[If[i == j,
      Max[.05 Abs[beta[[indices[[i]]]]], 10.^-3], 0.], {i, q}, {j, i}]],
  {structure, structures}];

pnBuildDesign[parameters_List, structures_List, theta_List, n_Integer] := Module[
  {engineStructures, design, expanded},
  engineStructures = Table[Join[structure, <|"Lambda" ->
      gaussianLambdaFromTheta[theta[[structure["ThetaRange"]]],
        structure["TermsPerGroup"]]|>], {structure, structures}];
  If[AnyTrue[engineStructures, #["Lambda"] === $Failed &], Return[$Failed]];
  design = nleRandomParameterDesign[parameters, engineStructures, n];
  expanded = paBuildLambda[theta, structures];
  If[FailureQ[design] || expanded === $Failed, $Failed,
    Join[design, <|"ExpandedLambda" -> expanded|>]]
];

pnMarginalMeans[compiled_Association, beta_List, parameterDesign_List,
    offsets_List, order_Integer, maxPoints_Integer] := Module[
  {parameters = compiled["ParameterSymbols"], expressions = compiled["ValueExpressions"],
   nodes, weights, answers, active, d, tuples, point, psi, terms, value},
  If[order < 1 || maxPoints < 1, Return[Failure["InvalidMarginalQuadrature", <||>]]];
  {nodes, weights} = nleHermiteRule[order];
  answers = Table[
    active = DeleteDuplicates@Cases[ArrayRules[parameterDesign[[i]]],
      ({_Integer, column_Integer} -> _) :> column];
    d = Length[active];
    If[d == 0,
      value = Quiet[Check[N[(expressions[[i]] /.
          Thread[parameters -> beta]) + offsets[[i]]], $Failed]],
      If[order^d > maxPoints,
        Return[Failure["NonlinearMarginalQuadratureGridTooLarge",
          <|"Observation" -> i, "Dimension" -> d, "PointCount" -> order^d|>]]];
      tuples = Tuples[Range[order], d];
      terms = Table[
        point = nodes[[tuple]];
        psi = N[beta + Sqrt[2.] parameterDesign[[i]][[All, active]].point];
        (Times @@ weights[[tuple]]) * Quiet[Check[N[expressions[[i]] /.
          Thread[parameters -> psi]], Indeterminate]], {tuple, tuples}];
      value = Total[terms]/Pi^(d/2.) + offsets[[i]]];
    If[!paFiniteQ[value], Return[Failure["NonlinearMarginalMeanFailure",
      <|"Observation" -> i|>]]]; N[value],
    {i, Length[parameterDesign]}];
  answers
];

pnUnavailableInference[parameters_List, beta_List, level_] := MapThread[
  <|"Parameter" -> paTermLabel[#1], "Estimate" -> #2,
    "StandardError" -> Indeterminate, "Statistic" -> Indeterminate,
    "StatisticType" -> "z", "DegreesOfFreedom" -> Infinity,
    "PValue" -> Indeterminate, "ConfidenceInterval" ->
      {Indeterminate, Indeterminate}, "ConfidenceLevel" -> level,
    "Method" -> "Unavailable"|> &, {parameters, beta}];

(* Nonlinear parameters commonly mix very different physical scales (for
   example, Orange has Asym around 200, xmid around 725, and a relative
   covariance factor of order one).  Optimize in dimensionless coordinates so
   that the deterministic simplex and alternate starts represent comparable
   relative moves. *)
pnScaledOptimize[evaluator_, initial_List, constrained_List,
    settings_Association] := Module[
  {scale = 1. + Abs[N[initial]], scaledEvaluator, scalarObjective, result,
   converted, requestedStarts = settings[OptimizationStarts], localSettings,
   scaledInitial, startVectors, screened, successfulScreens, selectedInitial,
   screenCounter = 0,
   natural, naturalRaw, projected, error, scaledNorm, scaledError,
   threshold, gradientKeys = {"Gradient", "ProjectedGradient", "GradientError"}},
  scaledEvaluator[z_?VectorQ] := evaluator[N[scale z]];
  scalarObjective[z_?VectorQ] := Module[{answer},
    screenCounter++;
    answer = Quiet[Check[scaledEvaluator[z], $Failed]];
    If[AssociationQ[answer], answer = Lookup[answer,
      "NegativeLogLikelihood", $Failed]];
    If[paFiniteQ[answer], N[answer], 10.^100]];
  scaledInitial = N[initial/scale];
  startVectors = Table[
    With[{candidate = If[k == 1, scaledInitial,
        scaledInitial + .15 Sin[(k - 1) Range[Length[scaledInitial]]]]},
      If[constrained === {}, candidate, ReplacePart[candidate,
        MapThread[Rule, {constrained,
          Clip[candidate[[constrained]], {0., Infinity}]}]]]],
    {k, requestedStarts}];
  screened = (<|"Point" -> #, "Value" -> scalarObjective[#]|> &) /@ startVectors;
  successfulScreens = Select[screened, #["Value"] < 10.^90 &];
  If[successfulScreens === {}, Return[$Failed]];
  selectedInitial = (First@SortBy[successfulScreens, #["Value"] &])["Point"];
  localSettings = Join[settings, <|OptimizationStarts -> 1|>];
  result = paNumericalOptimize[scaledEvaluator, selectedInitial, constrained,
    localSettings];
  If[result === $Failed, Return[$Failed]];
  natural = N[scale result["Parameters"]];
  naturalRaw = If[constrained === {}, natural, ReplacePart[natural,
    MapThread[Rule, {constrained,
      Sqrt[Clip[natural[[constrained]], {0., Infinity}]]}]]];
  converted = Join[result, <|
    "Parameters" -> natural, "RawParameters" -> naturalRaw,
    "Start" -> N[scale result["Start"]],
    "OptimizationScaling" -> scale,
    "StartsAttempted" -> requestedStarts,
    "StartsSucceeded" -> If[requestedStarts == 1, result["StartsSucceeded"],
      Length[successfulScreens]],
    "StartScreeningEvaluations" -> screenCounter,
    "StartScreeningMethod" -> If[requestedStarts == 1, None,
      "DeterministicObjectiveScreening"]|>];
  Do[If[VectorQ[Lookup[converted, key, {}]] &&
      Length[converted[key]] == Length[scale],
    converted = Join[converted, <|key -> N[converted[key]/scale]|>]],
    {key, gradientKeys}];
  If[VectorQ[Lookup[converted, "GradientStepSizes", {}]] &&
      Length[converted["GradientStepSizes"]] == Length[scale],
    converted = Join[converted, <|"GradientStepSizes" ->
      N[scale converted["GradientStepSizes"]]|>]];
  projected = Lookup[converted, "ProjectedGradient", {}];
  error = Lookup[converted, "GradientError", {}];
  threshold = Lookup[converted, "StationarityThreshold", Infinity];
  scaledNorm = If[paRealVectorQ[projected],
    Norm[projected*(1. + Abs[natural])]/(1. + Abs[converted["Objective"]]),
    Infinity];
  scaledError = If[paRealVectorQ[error],
    Norm[error*(1. + Abs[natural])]/(1. + Abs[converted["Objective"]]),
    Infinity];
  converted = Join[converted, <|
    "ProjectedGradientNorm" -> If[paRealVectorQ[projected],
      Norm[projected], Infinity],
    "ScaledProjectedGradientNorm" -> scaledNorm,
    "ScaledGradientError" -> scaledError,
    "GradientReliable" -> TrueQ[paFiniteQ[scaledNorm] && paFiniteQ[scaledError] &&
      scaledError <= Max[5. threshold, .25 Max[scaledNorm, threshold]]],
    "Converged" -> TrueQ[paFiniteQ[scaledNorm] && paFiniteQ[scaledError] &&
      scaledNorm <= threshold &&
      scaledError <= Max[5. threshold, .25 Max[scaledNorm, threshold]]]|>];
  converted
];

pnFitNonlinear[data_, model_, starts_, random_, variables_List,
    settings_Association] := Module[
  {prep, startRules, parameters, beta0, compiled, unresolved, nonsmoothHeads,
   structures, theta0, design0,
   initialEvaluation, sigma0, initial, diagonal, approximation, evaluator,
   optimum, pars, p, thetaCount, beta, theta, sigma, designInfo, parameterDesign,
   expandedLambda, residualBlocks, mode, outerEvaluation, nll, conditionalEval,
   populationEval, conditional, population, marginal, covarianceResult,
   fixedCovariance, entries, randomModes, randomEffects, randomCovariances,
   randomSD, randomCor, singular, warnings = {}, convergence, parameterCount,
   whitenedResiduals, level = settings[ConfidenceLevel], betaObjective,
   dfMethod = settings[DegreesOfFreedomMethod], quadratureFailure = None},
  paProgressNotify[settings, <|"Stage" -> "Preparing nonlinear model"|>];
  Scan[Function[option,
      If[!FreeQ[settings[option], Automatic],
        Message[NonlinearMixedEffectsModelFit::resauto, option -> settings[option]];
        Return[$Failed, Module]]],
    {ResidualCorrelation, VarianceFunction}];
  prep = gaussianPreprocessData[data, variables, <|
    "MissingDataMethod" -> settings[MissingDataMethod],
    "Weights" -> settings[Weights],
    "LinearOffsetFunction" -> settings[LinearOffsetFunction]|>];
  If[prep === $Failed, Message[NonlinearMixedEffectsModelFit::data, variables];
    Return[$Failed]];
  startRules = pnNormalizeStarts[starts];
  If[startRules === $Failed, Message[NonlinearMixedEffectsModelFit::spec, variables];
    Return[$Failed]];
  parameters = First /@ startRules; beta0 = N[Last /@ startRules]; p = Length[beta0];
  compiled = nleCompileModel[model, parameters, prep["Rules"]];
  If[FailureQ[compiled],
    Message[NonlinearMixedEffectsModelFit::model]; Return[$Failed]];
  unresolved = Lookup[compiled, "UnresolvedSymbols", {}];
  If[unresolved =!= {},
    Message[NonlinearMixedEffectsModelFit::sym,
      StringRiffle[ToString[#, InputForm] & /@ unresolved, ", "]];
    Return[$Failed]];
  nonsmoothHeads = Select[{Abs, Clip, UnitStep, Sign, Floor, Ceiling},
    !FreeQ[Unevaluated[model], #, Infinity, Heads -> True] &];
  If[nonsmoothHeads =!= {},
    Message[NonlinearMixedEffectsModelFit::nonsmooth,
      StringRiffle[SymbolName /@ nonsmoothHeads, ", "]]];
  structures = pnBuildStructures[random, prep["Rules"], parameters];
  If[structures === $Failed, Message[NonlinearMixedEffectsModelFit::spec, variables];
    Return[$Failed]];
  theta0 = pnInitialTheta[structures, beta0]; thetaCount = Length[theta0];
  design0 = pnBuildDesign[parameters, structures, theta0, Length[prep["Response"]]];
  If[design0 === $Failed, Message[NonlinearMixedEffectsModelFit::spec, variables];
    Return[$Failed]];
  initialEvaluation = nleEvaluateCompiled[compiled, beta0,
    ConstantArray[0., design0["SphericalRandomEffectCount"]],
    design0["ObservationParameterDesign"], prep["Offsets"]];
  If[FailureQ[initialEvaluation], Message[NonlinearMixedEffectsModelFit::model];
    Return[$Failed]];
  sigma0 = Quiet[StandardDeviation[prep["Response"] - initialEvaluation["Mean"]]];
  If[!paFiniteQ[sigma0] || sigma0 <= 10.^-6,
    sigma0 = Max[10.^-3, Quiet[StandardDeviation[prep["Response"]]]]];
  If[!paFiniteQ[sigma0], sigma0 = 1.];
  initial = Join[beta0, theta0, {Log[sigma0]}];
  diagonal = p + paThetaDiagonalPositions[structures];
  approximation = settings[LikelihoodApproximation];
  evaluator[outer_?VectorQ] := Module[
    {be, th, sig, localDesign, localResidual, localValue},
    be = outer[[;; p]]; th = outer[[p + 1 ;; p + thetaCount]];
    sig = Exp[Last[outer]];
    localDesign = pnBuildDesign[parameters, structures, th, Length[prep["Response"]]];
    If[localDesign === $Failed, Return[$Failed]];
    localResidual = paBuildResidualBlocks[settings, prep, sig, structures];
    If[localResidual === $Failed, Return[$Failed]];
    localValue = If[approximation === "Laplace",
      nleLaplaceMarginalNLL[compiled, be,
        ConstantArray[0., localDesign["SphericalRandomEffectCount"]],
        prep["Response"], localDesign["ObservationParameterDesign"], localResidual,
        prep["Offsets"], MaxIterations -> settings[InnerMaxIterations],
        "Tolerance" -> settings[ConvergenceTolerance],
        "Curvature" -> "GaussNewton"],
      nleAdaptiveGaussHermiteMarginalNLL[compiled, be,
        ConstantArray[0., localDesign["SphericalRandomEffectCount"]],
        prep["Response"], localDesign["ObservationParameterDesign"], localResidual,
        prep["Offsets"], MaxIterations -> settings[InnerMaxIterations],
        "Tolerance" -> settings[ConvergenceTolerance],
        "QuadratureOrder" -> settings[QuadratureOrder],
        "MaxQuadraturePoints" -> settings[MaxQuadraturePoints],
        "ComponentFactorization" -> True]];
    If[paQuadratureGridFailureQ[localValue], quadratureFailure = localValue];
    If[FailureQ[localValue] || !paFiniteQ[localValue], $Failed,
      <|"NegativeLogLikelihood" -> N[localValue]|>]
  ];
  If[approximation =!= "Laplace", evaluator[initial];
    If[quadratureFailure =!= None,
      paQuadratureGridMessage[NonlinearMixedEffectsModelFit, quadratureFailure, settings];
      Return[$Failed]]];
  optimum = pnScaledOptimize[evaluator, initial, diagonal, settings];
  If[quadratureFailure =!= None,
    paQuadratureGridMessage[NonlinearMixedEffectsModelFit, quadratureFailure, settings];
    Return[$Failed]];
  If[optimum === $Failed, Message[NonlinearMixedEffectsModelFit::opt]; Return[$Failed]];
  pars = optimum["Parameters"]; beta = pars[[;; p]];
  theta = pars[[p + 1 ;; p + thetaCount]]; sigma = Exp[Last[pars]];
  designInfo = pnBuildDesign[parameters, structures, theta, Length[prep["Response"]]];
  If[designInfo === $Failed, Message[NonlinearMixedEffectsModelFit::opt]; Return[$Failed]];
  parameterDesign = designInfo["ObservationParameterDesign"];
  expandedLambda = designInfo["ExpandedLambda"];
  residualBlocks = paBuildResidualBlocks[settings, prep, sigma, structures];
  If[residualBlocks === $Failed, Message[NonlinearMixedEffectsModelFit::opt]; Return[$Failed]];
  mode = nleConditionalMode[compiled, beta,
    ConstantArray[0., designInfo["SphericalRandomEffectCount"]], prep["Response"],
    parameterDesign, residualBlocks, prep["Offsets"],
    MaxIterations -> 2 settings[InnerMaxIterations],
    "Tolerance" -> settings[ConvergenceTolerance]/10.,
    "Curvature" -> If[approximation === "Laplace", "GaussNewton", "Observed"]];
  If[FailureQ[mode], Message[NonlinearMixedEffectsModelFit::opt]; Return[$Failed]];
  outerEvaluation = evaluator[pars];
  If[!AssociationQ[outerEvaluation], Message[NonlinearMixedEffectsModelFit::opt];
    Return[$Failed]];
  nll = outerEvaluation["NegativeLogLikelihood"];
  conditionalEval = nleEvaluateCompiled[compiled, beta, mode["Mode"],
    parameterDesign, prep["Offsets"]];
  populationEval = nleEvaluateCompiled[compiled, beta,
    ConstantArray[0., Length[mode["Mode"]]], parameterDesign, prep["Offsets"]];
  If[FailureQ[conditionalEval] || FailureQ[populationEval],
    Message[NonlinearMixedEffectsModelFit::opt]; Return[$Failed]];
  conditional = conditionalEval["Mean"]; population = populationEval["Mean"];
  paProgressNotify[settings, <|"Stage" -> "Computing marginal predictions"|>];
  marginal = pnMarginalMeans[compiled, beta, parameterDesign, prep["Offsets"],
    settings[QuadratureOrder], settings[MaxQuadraturePoints]];
  If[FailureQ[marginal], marginal = population;
    AppendTo[warnings, "Marginal nonlinear means could not be quadrature-evaluated; population means are reported in that property."]];
  betaObjective[be_?VectorQ] := Module[{answer = evaluator[Join[be, theta, {Log[sigma]}]]},
    If[AssociationQ[answer], answer["NegativeLogLikelihood"], $Failed]];
  paProgressNotify[settings, <|"Stage" -> "Computing fixed-effect covariance"|>];
  covarianceResult = nleFixedCovariance[betaObjective, beta, 10.^-4];
  If[FailureQ[covarianceResult],
    fixedCovariance = ConstantArray[Indeterminate, {p, p}];
    entries = pnUnavailableInference[parameters, beta, level];
    AppendTo[warnings, "Marginal fixed-effect covariance was not positive definite."],
    fixedCovariance = covarianceResult["FixedEffectCovariance"];
    entries = paNormalInference[beta, fixedCovariance, paTermLabel /@ parameters, level]];
  If[dfMethod =!= "Normal", AppendTo[warnings,
    "Nonlinear fixed-effect inference uses the normal approximation."]];
  randomModes = Normal[expandedLambda.mode["Mode"]];
  randomEffects = paRandomEffectAssociations[randomModes, structures];
  randomCovariances = paRandomCovariances[theta, structures, 1.];
  randomSD = Map[Sqrt[Clip[Diagonal[#], {0., Infinity}]] &, randomCovariances];
  randomCor = Map[paSafeCorrelation, randomCovariances];
  singular = AnyTrue[paThetaDiagonalPositions[structures], theta[[#]] <= paSingularTolerance &];
  convergence = Join[KeyTake[optimum, {"Converged", "ProjectedGradientNorm",
      "ScaledProjectedGradientNorm", "ProjectedGradient", "Gradient",
      "GradientError", "ScaledGradientError", "GradientStepSizes",
      "GradientReliable", "StationarityThreshold", "EvaluationCount",
      "StartsAttempted", "StartsSucceeded", "ConvergenceTolerance",
      "OptimizerMethod"}],
    <|"ConditionalModeConverged" -> TrueQ[mode["Converged"]],
      "ConditionalModeConvergenceLevel" -> Lookup[mode, "ConvergenceLevel", "Unknown"],
      "ConditionalModeIterations" -> mode["Iterations"],
      "ConditionalModeGradientNorm" -> mode["GradientNorm"]|>];
  If[!TrueQ[optimum["Converged"]], AppendTo[warnings,
    "The optimizer returned a finite estimate but the projected-gradient convergence criterion was not met."]];
  If[!TrueQ[mode["Converged"]], AppendTo[warnings,
    "The final nonlinear conditional mode did not converge."]];
  If[Lookup[mode, "ConvergenceLevel", ""] === "Relaxed", AppendTo[warnings,
    "The final nonlinear conditional mode met the relaxed fallback tolerance but not the requested tolerance."]];
  If[singular, AppendTo[warnings,
    "One or more random-effect dimensions are on the zero-variance boundary."]];
  whitenedResiduals = gaussianBlockWhiten[prep["Response"] - conditional, residualBlocks];
  parameterCount = p + thetaCount + 1;
  paMakeModel[<|
    "ModelType" -> "NonlinearMixedModel", "Method" -> "ML",
    "Approximation" -> approximation, "LikelihoodApproximation" -> approximation,
    "LaplaceCurvature" -> If[approximation === "Laplace", "GaussNewton", "Observed"],
    "Data" -> prep["Rows"], "Variables" -> variables,
    "Response" -> prep["Response"],
    "IncludedRowIndices" -> prep["KeptRowIndices"],
    "ExcludedRowIndices" -> prep["DroppedRowIndices"],
    "MissingDataMethod" -> prep["MissingDataMethod"],
    "ModelExpression" -> model, "ParameterSymbols" -> parameters,
    "FixedTerms" -> parameters, "BasisFunctions" -> parameters,
    "RandomTerms" -> Lookup[structures, "Terms"],
    "GroupingVariables" -> Lookup[structures, "GroupExpression"],
    "GroupingFactors" -> Lookup[structures, "GroupExpression"],
    "GroupLevels" -> AssociationThread[Lookup[structures, "Label"],
      Lookup[structures, "GroupLevels"]],
    "GroupLevelsByFactor" -> AssociationThread[Lookup[structures, "Label"],
      Lookup[structures, "GroupLevels"]],
    "Beta" -> beta, "FixedEffects" -> AssociationThread[paTermLabel /@ parameters, beta],
    "BestFitParameters" -> Thread[parameters -> beta],
    "FixedEffectTable" -> entries, "ParameterTable" -> entries,
    "ParameterTableEntries" -> entries, "FixedEffectCovariance" -> fixedCovariance,
    "FixedEffectCorrelationMatrix" -> If[paRealMatrixQ[fixedCovariance],
      paSafeCorrelation[fixedCovariance], fixedCovariance],
    "CovarianceMatrix" -> fixedCovariance,
    "RandomEffects" -> randomEffects, "RandomEffectsByFactor" -> randomEffects,
    "RandomEffectCovarianceMatrices" -> randomCovariances,
    "RandomEffectCovariances" -> randomCovariances,
    "RandomEffectStandardDeviations" -> randomSD,
    "RandomEffectCorrelationMatrices" -> randomCor,
    "VarianceComponents" -> Join[randomCovariances, <|"Residual" -> sigma^2|>],
    "ResidualVariance" -> sigma^2, "ResidualStandardDeviation" -> sigma,
    "Dispersion" -> sigma^2, "Family" -> "Gaussian", "LinkFunction" -> "Identity",
    "Weights" -> prep["Weights"], "Offsets" -> prep["Offsets"],
    "Trials" -> ConstantArray[1, Length[prep["Response"]]],
    "DesignMatrix" -> conditionalEval["ParameterGradient"],
    "FixedEffectsDesignMatrix" -> conditionalEval["ParameterGradient"],
    "RandomEffectsDesignMatrix" -> conditionalEval["RandomJacobian"],
    "PopulationPredictedResponse" -> population,
    "FixedEffectPredictedResponse" -> population,
    "ConditionalPredictedResponse" -> conditional,
    "PredictedResponse" -> conditional, "FittedResponse" -> conditional,
    "MarginalPredictedResponse" -> marginal,
    "MarginalResiduals" -> prep["Response"] - marginal,
    "ConditionalResiduals" -> prep["Response"] - conditional,
    "Residuals" -> prep["Response"] - conditional,
    "PearsonResiduals" -> whitenedResiduals,
    "DevianceResiduals" -> Sign[whitenedResiduals] Abs[whitenedResiduals],
    "LinearPredictor" -> conditional, "LogLikelihood" -> -nll,
    "Deviance" -> 2. nll, "AIC" -> 2. nll + 2. parameterCount,
    "BIC" -> 2. nll + Log[Length[prep["Response"]]] parameterCount,
    "DegreesOfFreedomMethod" -> "Normal",
    "OptimizationResult" -> KeyDrop[optimum, {"RawResult"}],
    "ConvergenceReport" -> convergence,
    "Converged" -> TrueQ[optimum["Converged"] && mode["Converged"]],
    "SingularFit" -> singular, "Warnings" -> warnings,
    "ConditionalModes" -> randomModes,
    "SphericalConditionalModes" -> mode["Mode"],
    "ConditionalParameterValues" -> conditionalEval["ParameterValues"],
    "RandomStructures" -> structures,
    "OffsetSpecification" -> settings[LinearOffsetFunction],
    "FamilyDefinition" -> geResolveFamily["Gaussian"]|>]
];

MixedEffectsModelFit[data_, fixed_List, random_, variables_List,
    rules : OptionsPattern[]] := Module[
  {settings = paOptionAssociation[MixedEffectsModelFit, {rules}], method},
  If[settings === $Failed, Return[$Failed]];
  If[!paCheckVariables[MixedEffectsModelFit, variables], Return[$Failed]];
  method = settings[Method]; If[!MemberQ[{"ML", "REML"}, method],
    Message[MixedEffectsModelFit::method, method]; Return[$Failed]];
  paWithProgress["Fitting Gaussian mixed-effects model", settings,
    Function[localSettings,
      paFitGaussian[data, fixed, random, variables, localSettings]]]
];

GeneralizedMixedEffectsModelFit[data_, fixed_List, random_, variables_List,
    rules : OptionsPattern[]] := Module[{settings = paOptionAssociation[
      GeneralizedMixedEffectsModelFit, {rules}]},
  If[settings === $Failed ||
      !paCheckVariables[GeneralizedMixedEffectsModelFit, variables], $Failed,
    paWithProgress["Fitting generalized mixed-effects model", settings,
      Function[localSettings,
        paFitGeneralized[data, fixed, random, variables, localSettings]]]]
];

NonlinearMixedEffectsModelFit[data_, model_, starts_List, random_, variables_List,
    rules : OptionsPattern[]] := Module[
  {settings = paOptionAssociation[NonlinearMixedEffectsModelFit, {rules}], method,
   approximation},
  If[settings === $Failed, Return[$Failed]];
  If[!paCheckVariables[NonlinearMixedEffectsModelFit, variables], Return[$Failed]];
  method = settings[Method]; approximation = settings[LikelihoodApproximation];
  Switch[method,
    "ML", Null,
    "Laplace", approximation = "Laplace",
    "AdaptiveGaussHermite" | "AGHQ", approximation = "AdaptiveGaussHermite",
    _, Message[NonlinearMixedEffectsModelFit::method, method]; Return[$Failed]];
  If[!MemberQ[{"Laplace", "AdaptiveGaussHermite"}, approximation],
    Message[NonlinearMixedEffectsModelFit::approx, approximation]; Return[$Failed]];
  settings = Join[settings, <|Method -> "ML", LikelihoodApproximation -> approximation|>];
  paWithProgress["Fitting nonlinear mixed-effects model", settings,
    Function[localSettings,
      pnFitNonlinear[data, model, starts, random, variables, localSettings]]]
];

(* Calls that match no definition report why instead of returning silently. *)
MixedEffectsModelFit[arguments___] /;
  (Message[MixedEffectsModelFit::args, Length[{arguments}]]; False) := Null;
GeneralizedMixedEffectsModelFit[arguments___] /;
  (Message[GeneralizedMixedEffectsModelFit::args, Length[{arguments}]]; False) := Null;
NonlinearMixedEffectsModelFit[arguments___] /;
  (Message[NonlinearMixedEffectsModelFit::args, Length[{arguments}]]; False) := Null;

End[];
EndPackage[];

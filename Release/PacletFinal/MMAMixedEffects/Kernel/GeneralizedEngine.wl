(* ::Package:: *)

(*
  Package-private generalized mixed-model numerical engine.

  The engine deliberately has no fitted-model or parsing policy.  It accepts
  numeric design matrices and standardized random effects u ~ N(0,I), making
  the likelihood code independently testable and reusable by the public API.
*)

Begin["MMAMixedEffects`Private`"];

ClearAll[
  geFiniteRealQ, glFastRealArrayQ, glRealMatrixQ, glRealVectorQ, geNormalizeVector, geNormalizeTrials, geValidWeightsQ, geLinkName,
  geLinkDefinition, geResolveFamily, geFamilyNames, geSafeMean,
  geFamilyParameters, geVarianceValues, geModeledResponseMeanValues,
  geModeledMeanDerivativeValues,
  geValidateResponse, geResponseMean, geLogDensity, geLogLikelihood,
  geLogLikelihoodVectorized,
  geInverseLinkValues, gePIRLSWorkingData, geOffsetValues,
  geRandomLinearPredictor, geObservationDerivatives,
  geConditionalComponents, geConditionalMode, geLogDetSPD,
  geLaplaceMarginalNLL, geHermiteRule, geLogSumExp,
  geRandomEffectComponents, geAGHQComponent,
  geAdaptiveGaussHermiteMarginalNLL, geResiduals,
  gePredictLinearPredictor, gePredictResponse
];

geFiniteRealQ[x_] := Quiet[TrueQ[NumericQ[N[x]] && Im[N[x]] == 0 &&
    -Infinity < N[x] < Infinity]];

(* Array-level validation: one packing attempt instead of an elementwise
   predicate.  Arrays that do not pack fall back to the elementwise test, so
   the set of accepted arrays is unchanged. *)
glFastRealArrayQ[a_] := Module[{values, packed},
  values = Which[
    Head[a] === SparseArray, Flatten[{a["NonzeroValues"], a["Background"]}],
    ListQ[a], a,
    True, Return[False]];
  If[values === {}, Return[True]];
  packed = Quiet[Developer`ToPackedArray[N[values]]];
  Developer`PackedArrayQ[packed, Real] &&
    TrueQ[Total[Abs[packed], Infinity] < Infinity]
];
glRealMatrixQ[m_] := MatrixQ[m] &&
  (glFastRealArrayQ[m] || MatrixQ[m, geFiniteRealQ]);
glRealVectorQ[v_] := VectorQ[v] &&
  (glFastRealArrayQ[v] || VectorQ[v, geFiniteRealQ]);

geNormalizeVector[value_, n_Integer, default_] := Which[
  value === Automatic || value === None, ConstantArray[N[default], n],
  geFiniteRealQ[value], ConstantArray[N[value], n],
  glRealVectorQ[value] && Length[value] == n, N[value],
  True, Failure["InvalidVector", <|"ExpectedLength" -> n, "Value" -> value|>]
];

geNormalizeTrials[value_, n_Integer] := Module[{v = geNormalizeVector[value, n, 1.]},
  If[FailureQ[v], Return[v]];
  If[v === {} || TrueQ[Min[v] >= 1. && Max[Abs[v - Round[v]]] < 10.^-10],
    Round[v], Failure["InvalidTrials", <|"Value" -> value|>]]
];

geValidWeightsQ[weights_] := glRealVectorQ[weights] &&
  (weights === {} || TrueQ[Min[weights] >= 0.]);

geLinkName[x_] := Module[{s = ToLowerCase[ToString[Unevaluated[x], InputForm]]},
  s = Last[StringSplit[StringReplace[s, "\"" -> ""], "`"]];
  Switch[s, "identitylink" | "identity", "Identity",
    "loglink" | "log", "Log", "logitlink" | "logit", "Logit",
    "probitlink" | "probit", "Probit",
    "complementarylogloglink" | "cloglog", "CLogLog",
    "logloglink" | "loglog", "LogLog",
    "inverselink" | "inverse" | "reciprocal", "Inverse",
    "inversesquarelink" | "inversesquaredlink" | "inversesquare", "InverseSquare",
    "sqrtlink" | "sqrt" | "squareroot", "Sqrt", _, ToString[x]]
];

geLinkDefinition[spec_Association] := Module[
  {inverse, first, second, link, linkDerivative, h = 10.^-5},
  inverse = Lookup[spec, "InverseLinkFunction", Lookup[spec, "InverseLink", Missing[]]];
  If[MissingQ[inverse] || Head[inverse] =!= Function,
    Return[Failure["InvalidCustomLink", <|"Link" -> spec|>]]];
  first = Lookup[spec, "InverseLinkDerivative", Automatic];
  second = Lookup[spec, "InverseLinkSecondDerivative", Automatic];
  first = If[first === Automatic,
    With[{f = inverse, step = h}, Function[{x}, (f[x + step] - f[x - step])/(2. step)]],
    first];
  second = If[second === Automatic,
    With[{f = inverse, step = h},
      Function[{x}, (f[x + step] - 2. f[x] + f[x - step])/step^2]], second];
  link = Lookup[spec, "LinkFunction", Missing["NotAvailable"]];
  linkDerivative = Lookup[spec, "LinkDerivative", Missing["NotAvailable"]];
  <|"Name" -> Lookup[spec, "Name", "Custom"], "Link" -> link,
    "LinkDerivative" -> linkDerivative, "InverseLink" -> inverse,
    "InverseLinkDerivative" -> first,
    "InverseLinkSecondDerivative" -> second, "Custom" -> True|>
];

geLinkDefinition[spec_] := Switch[geLinkName[spec],
  "Identity", <|"Name" -> "Identity", "Link" -> Function[{m}, m],
    "LinkDerivative" -> Function[{m}, 1.],
    "InverseLink" -> Function[{e}, e],
    "InverseLinkDerivative" -> Function[{e}, 1.],
    "InverseLinkSecondDerivative" -> Function[{e}, 0.]|>,
  "Log", <|"Name" -> "Log", "Link" -> Function[{m}, Log[m]],
    "LinkDerivative" -> Function[{m}, 1./m],
    "InverseLink" -> Function[{e}, Exp[e]],
    "InverseLinkDerivative" -> Function[{e}, Exp[e]],
    "InverseLinkSecondDerivative" -> Function[{e}, Exp[e]]|>,
  "Logit", <|"Name" -> "Logit", "Link" -> Function[{m}, Log[m/(1. - m)]],
    "LinkDerivative" -> Function[{m}, 1./(m*(1. - m))],
    "InverseLink" -> Function[{e}, 1./(1. + Exp[-e])],
    "InverseLinkDerivative" -> Function[{e}, With[{m = 1./(1. + Exp[-e])}, m*(1. - m)]],
    "InverseLinkSecondDerivative" -> Function[{e}, With[{m = 1./(1. + Exp[-e])},
      m*(1. - m)*(1. - 2. m)]]|>,
  "Probit", <|"Name" -> "Probit", "Link" -> Function[{m}, InverseCDF[NormalDistribution[], m]],
    "LinkDerivative" -> Function[{m}, 1./PDF[NormalDistribution[],
      InverseCDF[NormalDistribution[], m]]],
    "InverseLink" -> Function[{e}, CDF[NormalDistribution[], e]],
    "InverseLinkDerivative" -> Function[{e}, PDF[NormalDistribution[], e]],
    "InverseLinkSecondDerivative" -> Function[{e}, -e PDF[NormalDistribution[], e]]|>,
  "CLogLog", <|"Name" -> "CLogLog", "Link" -> Function[{m}, Log[-Log[1. - m]]],
    "LinkDerivative" -> Function[{m}, -1./((1. - m) Log[1. - m])],
    "InverseLink" -> Function[{e}, 1. - Exp[-Exp[e]]],
    "InverseLinkDerivative" -> Function[{e}, Exp[e - Exp[e]]],
    "InverseLinkSecondDerivative" -> Function[{e}, Exp[e - Exp[e]] (1. - Exp[e])]|>,
  "LogLog", <|"Name" -> "LogLog", "Link" -> Function[{m}, -Log[-Log[m]]],
    "LinkDerivative" -> Function[{m}, -1./(m Log[m])],
    "InverseLink" -> Function[{e}, Exp[-Exp[-e]]],
    "InverseLinkDerivative" -> Function[{e}, Exp[-e] Exp[-Exp[-e]]],
    "InverseLinkSecondDerivative" -> Function[{e}, With[{a = Exp[-e], m = Exp[-Exp[-e]]},
      a m (a - 1.)]]|>,
  "Inverse", <|"Name" -> "Inverse", "Link" -> Function[{m}, 1./m],
    "LinkDerivative" -> Function[{m}, -1./m^2],
    "InverseLink" -> Function[{e}, 1./e],
    "InverseLinkDerivative" -> Function[{e}, -1./e^2],
    "InverseLinkSecondDerivative" -> Function[{e}, 2./e^3]|>,
  "InverseSquare", <|"Name" -> "InverseSquare",
    "Link" -> Function[{m}, 1./m^2],
    "LinkDerivative" -> Function[{m}, -2./m^3],
    "InverseLink" -> Function[{e}, 1./Sqrt[e]],
    "InverseLinkDerivative" -> Function[{e}, -.5/e^(3./2.)],
    "InverseLinkSecondDerivative" -> Function[{e}, .75/e^(5./2.)]|>,
  "Sqrt", <|"Name" -> "Sqrt", "Link" -> Function[{m}, Sqrt[m]],
    "LinkDerivative" -> Function[{m}, 1./(2. Sqrt[m])],
    "InverseLink" -> Function[{e}, e^2],
    "InverseLinkDerivative" -> Function[{e}, 2. e],
    "InverseLinkSecondDerivative" -> Function[{e}, 2.]|>,
  _, Failure["UnknownLink", <|"Link" -> spec|>]
];

geFamilyNames[] := {"Gaussian", "Binomial", "Poisson", "Gamma", "InverseGaussian"};

geResolveFamily[family_, link_: Automatic] := Module[
  {name, requestedLink = link, definition, defaultLink, variance, domain,
   nllFirst, nllSecond, estimatedDispersion},
  If[AssociationQ[family] && KeyExistsQ[family, "Family"],
    name = Lookup[family, "Family"];
    requestedLink = If[requestedLink === Automatic, Lookup[family, "Link", Automatic], requestedLink],
    name = family];
  name = StringReplace[ToLowerCase[ToString[name, InputForm]], "\"" -> ""];
  name = Switch[name, "normal" | "gaussian", "Gaussian",
    "bernoulli" | "binomial", "Binomial", "poisson", "Poisson",
    "gamma", "Gamma", "inversegaussian" | "inverse gaussian" | "wald", "InverseGaussian",
    _, Return[Failure["UnknownFamily", <|"Family" -> family|>]]];
  defaultLink = Switch[name, "Gaussian", "Identity", "Binomial", "Logit",
    "Poisson", "Log", "Gamma", "Inverse", "InverseGaussian", "InverseSquare"];
  definition = geLinkDefinition[If[requestedLink === Automatic, defaultLink, requestedLink]];
  If[FailureQ[definition], Return[definition]];
  {variance, domain, nllFirst, nllSecond, estimatedDispersion} = Switch[name,
    "Gaussian", {Function[{m}, 1.], Function[{m}, True],
      Function[{y, m, phi, trials}, (m - y)/phi],
      Function[{y, m, phi, trials}, 1./phi], True},
    "Binomial", {Function[{m}, m*(1. - m)], Function[{m}, 0. < m < 1.],
      Function[{y, m, phi, trials}, (trials*m - y)/(m*(1. - m))],
      Function[{y, m, phi, trials}, y/m^2 + (trials - y)/(1. - m)^2], False},
    "Poisson", {Function[{m}, m], Function[{m}, m > 0.],
      Function[{y, m, phi, trials}, 1. - y/m],
      Function[{y, m, phi, trials}, y/m^2], False},
    "Gamma", {Function[{m}, m^2], Function[{m}, m > 0.],
      Function[{y, m, phi, trials}, (1./phi) (1./m - y/m^2)],
      Function[{y, m, phi, trials}, (1./phi) (-1./m^2 + 2. y/m^3)], True},
    "InverseGaussian", {Function[{m}, m^3], Function[{m}, m > 0.],
      Function[{y, m, phi, trials}, (m - y)/(phi m^3)],
      Function[{y, m, phi, trials}, (3. y - 2. m)/(phi m^4)], True}
  ];
  Join[<|"Family" -> name, "DefaultLink" -> defaultLink,
    "VarianceFunction" -> variance, "MeanDomainQ" -> domain,
    "NegativeLogDensityFirstDerivative" -> nllFirst,
    "NegativeLogDensitySecondDerivative" -> nllSecond,
    "DispersionEstimated" -> estimatedDispersion,
    "WeightInterpretation" -> "Frequency",
    "OffsetScale" -> "LinearPredictor"|>, definition]
];

geSafeMean[family_Association, mu_] := Switch[family["Family"],
  "Binomial", Clip[N[mu], {10.^-12, 1. - 10.^-12}],
  "Beta" | "BetaBinomial", Clip[N[mu], {10.^-12, 1. - 10.^-12}],
  "Poisson" | "Gamma" | "InverseGaussian", Clip[N[mu], {10.^-12, Infinity}],
  "NegativeBinomial1" | "NegativeBinomial2" | "NegativeBinomial12" |
    "ZeroInflatedPoisson" | "HurdlePoisson" |
    "ZeroInflatedNegativeBinomial1" | "ZeroInflatedNegativeBinomial2" |
    "ZeroInflatedNegativeBinomial12" | "HurdleNegativeBinomial1" |
    "HurdleNegativeBinomial2" | "HurdleNegativeBinomial12" | "LogNormal",
      Clip[N[mu], {10.^-12, Infinity}],
  _, N[mu]
];

geFamilyParameters[family_Association, dispersion_] := Module[
  {parameters = Lookup[family, "Parameters", <||>], base, baseParameters},
  If[!AssociationQ[parameters], parameters = <||>];
  If[(KeyExistsQ[family, "DispersionRole"] ||
        KeyExistsQ[family, "BaseFamily"]) &&
      !NameQ["MMAMixedEffects`Private`afSetPrimaryDispersion"],
    Return[Failure["AdvancedFamilyEngineUnavailable", <|
      "Family" -> Lookup[family, "Family", Missing["Unknown"]],
      "RequiredSymbol" ->
        "MMAMixedEffects`Private`afSetPrimaryDispersion"|>]]];
  If[KeyExistsQ[family, "BaseFamily"],
    base = family["BaseFamily"];
    baseParameters = KeyDrop[parameters, "ZeroProbability"];
    baseParameters = afSetPrimaryDispersion[baseParameters,
      base["Family"], dispersion];
    Join[baseParameters, KeyTake[parameters, {"ZeroProbability"}]],
    If[KeyExistsQ[family, "DispersionRole"],
      afSetPrimaryDispersion[parameters, family["Family"], dispersion], parameters]
  ]
];

(* Return variance on the same scale as geResponseMean.  Advanced families
   carry their fitted ancillary parameter inside ParameterizedVarianceFunction;
   multiplying by the generic GLM scale again would double-disperse them. *)
geVarianceValues[family_Association, mu_List, dispersion_, trials_List] := Module[
  {parameters = geFamilyParameters[family, dispersion], values},
  values = If[KeyExistsQ[family, "ParameterizedVarianceFunction"],
    MapThread[family["ParameterizedVarianceFunction"][#1, parameters, #2] &,
      {mu, trials}],
    N[dispersion] (family["VarianceFunction"] /@ mu)];
  Which[
    family["Family"] === "Binomial", N[values/trials],
    family["Family"] === "BetaBinomial", N[values/trials^2],
    True, N[values]
  ]
];

geModeledResponseMeanValues[family_Association, mu_List, dispersion_, trials_List] :=
  Module[{parameters = geFamilyParameters[family, dispersion]},
    If[KeyExistsQ[family, "MeanFunction"],
      N[MapThread[family["MeanFunction"][#1, parameters, #2] &, {mu, trials}]],
      N[mu]]
  ];

geModeledMeanDerivativeValues[family_Association, eta_List, dispersion_, trials_List] :=
  Module[{parameters = geFamilyParameters[family, dispersion], h, one},
    If[!TrueQ[Lookup[family, "MarginalMeanDiffersFromConditionalMean", False]],
      Return[N[family["InverseLinkDerivative"] /@ eta]]];
    one[e_, trial_] := Module[{step = 10.^-5 Max[1., Abs[N[e]]], upper, lower},
      upper = family["InverseLink"][N[e] + step];
      lower = family["InverseLink"][N[e] - step];
      (family["MeanFunction"][upper, parameters, trial] -
        family["MeanFunction"][lower, parameters, trial])/(2. step)
    ];
    N[MapThread[one, {eta, trials}]]
  ];

geValidateResponse[family_, response_List, trials_: Automatic] := Module[
  {fam = If[AssociationQ[family] && KeyExistsQ[family, "VarianceFunction"], family,
      geResolveFamily[family]], y = N[response], m},
  If[FailureQ[fam] || !glRealVectorQ[y], Return[False]];
  m = geNormalizeTrials[trials, Length[y]]; If[FailureQ[m], Return[False]];
  If[KeyExistsQ[fam, "SupportQ"],
    Return[And @@ MapThread[TrueQ[fam["SupportQ"][#1, #2]] &, {y, m}]]];
  Switch[fam["Family"],
    "Gaussian", True,
    "Binomial", y === {} || TrueQ[Min[y] >= 0. && Min[m - y] >= 0. &&
      Max[Abs[y - Round[y]]] < 10.^-10],
    "Poisson", y === {} || TrueQ[Min[y] >= 0. && Max[Abs[y - Round[y]]] < 10.^-10],
    "Gamma" | "InverseGaussian", y === {} || TrueQ[Min[y] > 0.], _, False]
];

geResponseMean[family_Association, y_List, trials_List] :=
  If[MemberQ[{"Binomial", "BetaBinomial"}, family["Family"]], N[y/trials], N[y]];

geLogDensity[family_, y_?geFiniteRealQ, mu_?geFiniteRealQ,
    dispersion_: 1., weight_: 1., trials_: 1] := Module[
  {fam = If[AssociationQ[family] && KeyExistsQ[family, "VarianceFunction"], family,
      geResolveFamily[family]], m, phi = N[dispersion], w = N[weight], k = N[trials],
   a, parameters},
  If[FailureQ[fam] || phi <= 0. || w < 0., Return[-Infinity]];
  m = geSafeMean[fam, mu];
  If[w == 0., Return[0.]];
  If[KeyExistsQ[fam, "LogDensityFunction"],
    parameters = geFamilyParameters[fam, phi];
    Return[w fam["LogDensityFunction"][y, m, parameters, k]]];
  w Switch[fam["Family"],
    "Gaussian", -.5 (Log[2. Pi phi] + (y - m)^2/phi),
    "Binomial", LogGamma[k + 1.] - LogGamma[y + 1.] - LogGamma[k - y + 1.] +
      y Log[m] + (k - y) Log[1. - m],
    "Poisson", y Log[m] - m - LogGamma[y + 1.],
    "Gamma", a = 1./phi; (a - 1.) Log[y] - y/(phi m) - LogGamma[a] -
      a Log[phi m],
    "InverseGaussian", -.5 (Log[2. Pi phi y^3] + (y - m)^2/(phi y m^2)),
    _, -Infinity]
];

geLogLikelihood[family_, y_List, mu_List, dispersion_: 1., weights_: Automatic,
    trials_: Automatic] := Module[{n = Length[y], w, m},
  If[Length[mu] =!= n, Return[Failure["LengthMismatch", <||>]]];
  w = geNormalizeVector[weights, n, 1.]; m = geNormalizeTrials[trials, n];
  If[FailureQ[w] || FailureQ[m] || !geValidWeightsQ[w],
    Return[Failure["InvalidLikelihoodInputs", <||>]]];
  With[{fast = geLogLikelihoodVectorized[family, N[y], N[mu], dispersion, w, m]},
    If[fast =!= None, Return[fast]]];
  Total[MapThread[geLogDensity[family, #1, #2, dispersion, #3, #4] &,
    {N[y], N[mu], w, m}]]
];

(* Whole-vector evaluation of the five core exponential-family densities.
   The formulas are those of geLogDensity; only the looping differs.  Returns
   None whenever an input is outside the plain case (advanced family, a
   non-machine-real entry, a nonpositive dispersion, a negative weight), so
   the elementwise definition above remains the reference and the fallback. *)
geLogLikelihoodVectorized[family_, y_List, mu_List, dispersion_, w_List, trials_List] := Module[
  {fam = If[AssociationQ[family] && KeyExistsQ[family, "VarianceFunction"], family,
      geResolveFamily[family]], phi = N[dispersion], keep, yy, mm, ww, kk, a, terms, total},
  If[!AssociationQ[fam] || KeyExistsQ[fam, "LogDensityFunction"] ||
      !MemberQ[{"Gaussian", "Binomial", "Poisson", "Gamma", "InverseGaussian"},
        fam["Family"]] || y === {} || !geFiniteRealQ[phi] || phi <= 0. ||
      !glFastRealArrayQ[y] || !glFastRealArrayQ[mu] || !glFastRealArrayQ[w] ||
      !glFastRealArrayQ[trials] || Min[w] < 0., Return[None]];
  keep = Flatten[Position[w, _?Positive, {1}, Heads -> False]];
  If[keep === {}, Return[0.]];
  yy = N[y[[keep]]]; ww = N[w[[keep]]]; kk = N[trials[[keep]]];
  mm = geSafeMean[fam, N[mu[[keep]]]];
  terms = Quiet[Switch[fam["Family"],
    "Gaussian", -.5 (Log[2. Pi phi] + (yy - mm)^2/phi),
    "Binomial", LogGamma[kk + 1.] - LogGamma[yy + 1.] - LogGamma[kk - yy + 1.] +
      yy Log[mm] + (kk - yy) Log[1. - mm],
    "Poisson", yy Log[mm] - mm - LogGamma[yy + 1.],
    "Gamma", a = 1./phi; (a - 1.) Log[yy] - yy/(phi mm) - LogGamma[a] -
      a Log[phi mm],
    "InverseGaussian", -.5 (Log[2. Pi phi yy^3] + (yy - mm)^2/(phi yy mm^2))]];
  (* Any non-machine-real term (a boundary logarithm, for instance) is left to
     the elementwise reference so that edge behaviour is identical. *)
  If[!glFastRealArrayQ[terms] || Length[terms] =!= Length[yy], Return[None]];
  total = ww.terms;
  If[geFiniteRealQ[total], total, None]
];

geInverseLinkValues[family_Association, eta_List] :=
  geSafeMean[family, family["InverseLink"] /@ N[eta]];

Options[gePIRLSWorkingData] = {Weights -> Automatic, LinearOffsetFunction -> None,
  "Trials" -> Automatic, "Dispersion" -> 1.};

gePIRLSWorkingData[eta_List, response_List, family_, OptionsPattern[]] := Module[
  {fam = If[AssociationQ[family] && KeyExistsQ[family, "VarianceFunction"], family,
      geResolveFamily[family]], n = Length[response], y = N[response], mu, dmu,
   variance, weights, trials, responseMean, phi = N[OptionValue["Dispersion"]],
   workingResponse, workingWeights, modeledMean, derivatives, curvature},
  If[FailureQ[fam] || Length[eta] =!= n || phi <= 0.,
    Return[Failure["InvalidPIRLSInputs", <||>]]];
  weights = geNormalizeVector[OptionValue[Weights], n, 1.];
  trials = geNormalizeTrials[OptionValue["Trials"], n];
  If[FailureQ[weights] || FailureQ[trials] || !geValidWeightsQ[weights] ||
      !geValidateResponse[fam, y, trials],
    Return[Failure["InvalidResponse", <|"Family" -> fam["Family"]|>]]];
  mu = geInverseLinkValues[fam, eta];
  dmu = N[fam["InverseLinkDerivative"] /@ eta];
  variance = geVarianceValues[fam, mu, phi, trials];
  responseMean = geResponseMean[fam, y, trials];
  modeledMean = geModeledResponseMeanValues[fam, mu, phi, trials];
  If[TrueQ[Lookup[fam, "UseExactLikelihoodDerivatives", False]],
    derivatives = geObservationDerivatives[fam, y, N[eta], phi, trials];
    curvature = Map[Max[N[#], 10.^-8] &, derivatives["SecondEta"]];
    workingResponse = N[eta - derivatives["FirstEta"]/curvature];
    workingWeights = N[weights*curvature],
    workingResponse = N[eta + (responseMean - modeledMean)/
      geModeledMeanDerivativeValues[fam, N[eta], phi, trials]];
    workingWeights = N[weights*dmu^2/variance]
  ];
  <|"LinearPredictor" -> N[eta], "Mean" -> modeledMean,
    "ConditionalMean" -> mu,
    "ResponseMean" -> responseMean, "WorkingResponse" -> workingResponse,
    "WorkingWeights" -> workingWeights, "InverseLinkDerivative" -> dmu,
    "Variance" -> variance, "ObservationWeights" -> weights,
    "Trials" -> trials, "Dispersion" -> phi|>
];

geOffsetValues[offset_, n_Integer, observations_: Automatic] := Module[{v},
  v = Which[offset === None || offset === Automatic, ConstantArray[0., n],
    geFiniteRealQ[offset], ConstantArray[N[offset], n],
    glRealVectorQ[offset] && Length[offset] == n, N[offset],
    Head[offset] === Function && observations =!= Automatic && Length[observations] == n,
      Quiet[Check[N[offset /@ observations], $Failed]],
    True, $Failed];
  If[v === $Failed || !glRealVectorQ[v] || Length[v] =!= n,
    Failure["InvalidLinearOffsetFunction", <|"Value" -> offset|>], v]
];

geRandomLinearPredictor[beta_List, u_List, x_, z_, lambda_, offset_List] := Module[
  {xx = SparseArray[N[x]], zz = SparseArray[N[z]], ll = SparseArray[N[lambda]], a},
  a = SparseArray[zz.ll];
  <|"LinearPredictor" -> N[xx.N[beta] + a.N[u] + offset],
    "RandomDesign" -> a, "FixedDesign" -> xx|>
];

geObservationDerivatives[family_Association, y_List, eta_List, dispersion_,
    trials_List] := Module[{mu, d1, d2, firstMu, secondMu, firstEta, secondEta},
  mu = geInverseLinkValues[family, eta];
  d1 = N[family["InverseLinkDerivative"] /@ eta];
  d2 = N[family["InverseLinkSecondDerivative"] /@ eta];
  firstMu = MapThread[family["NegativeLogDensityFirstDerivative"][#1, #2,
      dispersion, #3] &, {y, mu, trials}];
  secondMu = MapThread[family["NegativeLogDensitySecondDerivative"][#1, #2,
      dispersion, #3] &, {y, mu, trials}];
  firstEta = firstMu d1;
  secondEta = secondMu d1^2 + firstMu d2;
  <|"Mean" -> mu, "FirstEta" -> N[firstEta], "SecondEta" -> N[secondEta],
    "InverseLinkDerivative" -> d1|>
];

Options[geConditionalComponents] = {Weights -> Automatic,
  LinearOffsetFunction -> None, "Observations" -> Automatic,
  "Trials" -> Automatic, "Dispersion" -> 1.};

geConditionalComponents[beta_List, u_List, response_List, x_, z_, lambda_, family_,
    OptionsPattern[]] := Module[
  {fam = If[AssociationQ[family] && KeyExistsQ[family, "VarianceFunction"], family,
      geResolveFamily[family]], n = Length[response], weights, trials, offset,
   linear, eta, derivatives, logLikelihood, a, weightedFirst, weightedSecond,
   hessian, gradient, objective, phi = N[OptionValue["Dispersion"]]},
  If[FailureQ[fam] || phi <= 0., Return[Failure["InvalidFamily", <||>]]];
  weights = geNormalizeVector[OptionValue[Weights], n, 1.];
  trials = geNormalizeTrials[OptionValue["Trials"], n];
  offset = geOffsetValues[OptionValue[LinearOffsetFunction], n,
    OptionValue["Observations"]];
  If[AnyTrue[{weights, trials, offset}, FailureQ] || !geValidWeightsQ[weights] ||
      !geValidateResponse[fam, response, trials],
    Return[Failure["InvalidConditionalInputs", <||>]]];
  linear = geRandomLinearPredictor[beta, u, x, z, lambda, offset];
  eta = linear["LinearPredictor"]; a = linear["RandomDesign"];
  derivatives = geObservationDerivatives[fam, N[response], eta, phi, trials];
  logLikelihood = geLogLikelihood[fam, N[response], derivatives["Mean"], phi,
    weights, trials];
  If[FailureQ[logLikelihood], Return[logLikelihood]];
  weightedFirst = weights derivatives["FirstEta"];
  weightedSecond = weights derivatives["SecondEta"];
  objective = -logLikelihood + .5 N[u].N[u];
  gradient = N[Transpose[a].weightedFirst + u];
  hessian = SparseArray[IdentityMatrix[Length[u], SparseArray] +
    Transpose[a].SparseArray[Band[{1, 1}] -> weightedSecond, {n, n}].a];
  <|"Objective" -> N[objective], "LogLikelihood" -> N[logLikelihood],
    "LinearPredictor" -> eta, "Mean" -> derivatives["Mean"],
    "Gradient" -> gradient, "Hessian" -> hessian,
    "RandomDesign" -> a, "FirstEta" -> derivatives["FirstEta"],
    "SecondEta" -> derivatives["SecondEta"], "Weights" -> weights,
    "Trials" -> trials, "Dispersion" -> phi, "Offset" -> offset,
    "Family" -> fam|>
];

Options[geConditionalMode] = Join[Options[geConditionalComponents],
  {MaxIterations -> 100, "Tolerance" -> 10.^-9}];

geConditionalMode[beta_List, initialU_List, response_List, x_, z_, lambda_, family_,
    OptionsPattern[]] := Module[
  {u = N[initialU], comp, step, factor, candidate, candidateComp, accepted,
   iteration = 0, converged = False, requestedConverged = False,
   convergenceLevel = "NotConverged", gradientNorm = Infinity,
   tolerance = OptionValue["Tolerance"], componentOptions, loopFailure = None},
  componentOptions = Sequence[Weights -> OptionValue[Weights],
    LinearOffsetFunction -> OptionValue[LinearOffsetFunction],
    "Observations" -> OptionValue["Observations"],
    "Trials" -> OptionValue["Trials"], "Dispersion" -> OptionValue["Dispersion"]];
  Do[
    iteration = k;
    comp = geConditionalComponents[beta, u, response, x, z, lambda, family,
      componentOptions];
    If[FailureQ[comp], loopFailure = comp; Break[]];
    step = Quiet[Check[-LinearSolve[comp["Hessian"], comp["Gradient"]], $Failed]];
    If[step === $Failed || !glRealVectorQ[step],
      loopFailure = Failure["SingularConditionalHessian", <|"Iteration" -> k|>];
      Break[]];
    If[Norm[step] <= tolerance*(1. + Norm[u]),
      converged = True; requestedConverged = True; Break[]];
    factor = 1.; accepted = False;
    While[factor >= 2.^-14 && !accepted,
      candidate = u + factor step;
      candidateComp = geConditionalComponents[beta, candidate, response, x, z,
        lambda, family, componentOptions];
      If[!FailureQ[candidateComp] && candidateComp["Objective"] <= comp["Objective"],
        u = candidate; comp = candidateComp; accepted = True, factor /= 2.]];
    If[!accepted,
      loopFailure = Failure["ConditionalLineSearchFailed", <|"Iteration" -> k|>];
      Break[]],
    {k, OptionValue[MaxIterations]}];
  If[FailureQ[loopFailure], Return[loopFailure]];
  comp = geConditionalComponents[beta, u, response, x, z, lambda, family,
    componentOptions];
  If[!FailureQ[comp],
    gradientNorm = Norm[comp["Gradient"]];
    If[gradientNorm <= tolerance*(1. + Norm[u]),
      converged = True; requestedConverged = True,
      If[gradientNorm <= 10.*tolerance*(1. + Norm[u]), converged = True]];
    convergenceLevel = Which[requestedConverged, "Requested",
      converged, "Relaxed", True, "NotConverged"]];
  If[FailureQ[comp], comp, Join[comp, <|"Mode" -> u, "Iterations" -> iteration,
    "Converged" -> converged, "ConvergenceLevel" -> convergenceLevel,
    "GradientNorm" -> gradientNorm|>]]
];

geLogDetSPD[m_] := Module[{c = Quiet[Check[CholeskyDecomposition[N[m]], $Failed]]},
  If[c === $Failed, Failure["NotPositiveDefinite", <||>],
    2. Total[Log[Abs[Diagonal[c]]]]]
];

Options[geLaplaceMarginalNLL] = Options[geConditionalComponents];

geLaplaceMarginalNLL[beta_List, uMode_List, response_List, x_, z_, lambda_, family_,
    OptionsPattern[]] := Module[{comp, logDet},
  comp = geConditionalComponents[beta, uMode, response, x, z, lambda, family,
    Weights -> OptionValue[Weights],
    LinearOffsetFunction -> OptionValue[LinearOffsetFunction],
    "Observations" -> OptionValue["Observations"],
    "Trials" -> OptionValue["Trials"], "Dispersion" -> OptionValue["Dispersion"]];
  If[FailureQ[comp], Return[comp]];
  logDet = geLogDetSPD[comp["Hessian"]]; If[FailureQ[logDet], Return[logDet]];
  N[comp["Objective"] + .5 logDet]
];

geHermiteRule[order_Integer?Positive] := geHermiteRule[order] = Module[
  {j, values, vectors, ordering},
  If[order == 1, Return[{{0.}, {Sqrt[Pi]}}]];
  j = SparseArray[{Band[{1, 2}] -> Sqrt[Range[order - 1]/2.],
      Band[{2, 1}] -> Sqrt[Range[order - 1]/2.]}, {order, order}];
  {values, vectors} = Eigensystem[N[j]]; ordering = Ordering[values];
  {values[[ordering]], Sqrt[Pi] vectors[[ordering, 1]]^2}
];

geLogSumExp[values_List] := Module[{m = Max[values]},
  If[m === -Infinity, -Infinity, m + Log[Total[Exp[values - m]]]]
];

geRandomEffectComponents[a_SparseArray] := Module[
  {n = First[Dimensions[a]], q = Last[Dimensions[a]], parent = Range[Last[Dimensions[a]]],
   find, unite, rowColumns, rules, components, rowsByComponent, fixedRows},
  find[i_Integer] := Module[{j = i}, While[parent[[j]] =!= j, j = parent[[j]]]; j];
  unite[i_Integer, j_Integer] := Module[{ri = find[i], rj = find[j]},
    If[ri =!= rj, parent[[rj]] = ri]];
  rowColumns = ConstantArray[{}, n];
  rules = Select[ArrayRules[a], MatchQ[First[#], {_Integer, _Integer}] &];
  Scan[(rowColumns[[First[First[#]]]] = Append[rowColumns[[First[First[#]]]],
      Last[First[#]]]) &, rules];
  Scan[Function[columns,
    If[Length[columns] > 1,
      Scan[Function[column, unite[First[columns], column]], Rest[columns]]]],
    rowColumns];
  Do[parent[[i]] = find[i], {i, q}];
  components = Values[GroupBy[Range[q], parent[[#]] &]];
  rowsByComponent = Table[Select[Range[n],
      Intersection[rowColumns[[#]], component] =!= {} &], {component, components}];
  fixedRows = Select[Range[n], rowColumns[[#]] === {} &];
  <|"RandomEffectIndices" -> components, "ObservationIndices" -> rowsByComponent,
    "FixedOnlyObservationIndices" -> fixedRows|>
];

geAGHQComponent[mode_List, hessian_, baseEta_List, a_, y_List, family_Association,
    dispersion_, weights_List, trials_List, order_Integer, maxPoints_Integer] := Module[
  {dimension = Length[mode], nodes, nodeWeights, tuples, r, logJacobian,
   logTerms, point, u, eta, mu, logLikelihood, logPrior, pointCount},
  pointCount = order^dimension;
  If[pointCount > maxPoints, Return[Failure["QuadratureGridTooLarge",
    <|"Dimension" -> dimension, "Order" -> order, "PointCount" -> pointCount,
      "MaxQuadraturePoints" -> maxPoints|>]]];
  {nodes, nodeWeights} = geHermiteRule[order];
  tuples = Tuples[Range[order], dimension];
  r = Quiet[Check[CholeskyDecomposition[N[hessian]], $Failed]];
  If[r === $Failed, Return[Failure["NotPositiveDefinite", <||>]]];
  logJacobian = .5 dimension Log[2.] - Total[Log[Abs[Diagonal[r]]]];
  logTerms = Table[
    point = nodes[[tuple]];
    u = mode + Sqrt[2.] LinearSolve[r, point];
    eta = N[baseEta + a.u]; mu = geInverseLinkValues[family, eta];
    logLikelihood = geLogLikelihood[family, y, mu, dispersion, weights, trials];
    logPrior = -.5 u.u - .5 dimension Log[2. Pi];
    Total[Log[nodeWeights[[tuple]]]] + Total[point^2] + logLikelihood + logPrior,
    {tuple, tuples}];
  N[logJacobian + geLogSumExp[logTerms]]
];

Options[geAdaptiveGaussHermiteMarginalNLL] = Join[Options[geConditionalComponents],
  {"QuadratureOrder" -> 7, "MaxQuadraturePoints" -> 200000,
   "ComponentFactorization" -> True}];

geAdaptiveGaussHermiteMarginalNLL[beta_List, uMode_List, response_List, x_, z_,
    lambda_, family_, OptionsPattern[]] := Module[
  {order = OptionValue["QuadratureOrder"], maxPoints = OptionValue["MaxQuadraturePoints"],
   factor = TrueQ[OptionValue["ComponentFactorization"]], fam, comp, a, structure,
   etaBase, offset, weights, trials, phi, randomIndices, observationIndices,
   fixedRows, componentLogIntegrals = {}, localLogIntegral, fixedLogLikelihood = 0.,
   rows, cols, hessian, quadratureFailure = None},
  If[!IntegerQ[order] || order < 1 || !IntegerQ[maxPoints] || maxPoints < 1,
    Return[Failure["InvalidQuadratureSpecification", <||>]]];
  fam = If[AssociationQ[family] && KeyExistsQ[family, "VarianceFunction"], family,
    geResolveFamily[family]]; If[FailureQ[fam], Return[fam]];
  comp = geConditionalComponents[beta, uMode, response, x, z, lambda, fam,
    Weights -> OptionValue[Weights],
    LinearOffsetFunction -> OptionValue[LinearOffsetFunction],
    "Observations" -> OptionValue["Observations"],
    "Trials" -> OptionValue["Trials"], "Dispersion" -> OptionValue["Dispersion"]];
  If[FailureQ[comp], Return[comp]];
  a = comp["RandomDesign"]; offset = comp["Offset"];
  etaBase = N[SparseArray[N[x]].N[beta] + offset];
  weights = comp["Weights"]; trials = comp["Trials"]; phi = comp["Dispersion"];
  If[factor, structure = geRandomEffectComponents[a],
    structure = <|"RandomEffectIndices" -> {Range[Length[uMode]]},
      "ObservationIndices" -> {Range[Length[response]]},
      "FixedOnlyObservationIndices" -> {}|>];
  randomIndices = structure["RandomEffectIndices"];
  observationIndices = structure["ObservationIndices"];
  fixedRows = structure["FixedOnlyObservationIndices"];
  If[fixedRows =!= {}, fixedLogLikelihood = geLogLikelihood[fam,
    N[response[[fixedRows]]], geInverseLinkValues[fam, etaBase[[fixedRows]]], phi,
    weights[[fixedRows]], trials[[fixedRows]]]];
  Do[
    rows = observationIndices[[k]]; cols = randomIndices[[k]];
    hessian = comp["Hessian"][[cols, cols]];
    localLogIntegral = geAGHQComponent[uMode[[cols]], hessian, etaBase[[rows]],
      a[[rows, cols]], N[response[[rows]]], fam, phi, weights[[rows]], trials[[rows]],
      order, maxPoints];
    If[FailureQ[localLogIntegral], quadratureFailure = localLogIntegral; Break[]];
    AppendTo[componentLogIntegrals, localLogIntegral], {k, Length[randomIndices]}];
  If[FailureQ[quadratureFailure], Return[quadratureFailure]];
  N[-fixedLogLikelihood - Total[componentLogIntegrals]]
];

Options[geResiduals] = {Weights -> Automatic, "Trials" -> Automatic,
  "Dispersion" -> 1.};

geResiduals[response_List, mu_List, eta_List, family_, type_,
    OptionsPattern[]] := Module[
  {fam = If[AssociationQ[family] && KeyExistsQ[family, "VarianceFunction"], family,
      geResolveFamily[family]], n = Length[response], y = N[response], weights,
   trials, phi = N[OptionValue["Dispersion"]], responseMean, modeledMean,
   variance, dmu, unitDeviance, raw, advancedUnitDeviance},
  If[FailureQ[fam] || Length[mu] =!= n || Length[eta] =!= n,
    Return[Failure["InvalidResidualInputs", <||>]]];
  weights = geNormalizeVector[OptionValue[Weights], n, 1.];
  trials = geNormalizeTrials[OptionValue["Trials"], n];
  If[FailureQ[weights] || FailureQ[trials] || !geValidWeightsQ[weights],
    Return[Failure["InvalidResidualInputs", <||>]]];
  responseMean = geResponseMean[fam, y, trials];
  variance = geVarianceValues[fam, geSafeMean[fam, mu], phi, trials];
  modeledMean = geModeledResponseMeanValues[fam, geSafeMean[fam, mu], phi, trials];
  dmu = geModeledMeanDerivativeValues[fam, N[eta], phi, trials];
  raw = responseMean - modeledMean;
  advancedUnitDeviance[yObserved_, baseMean_, observedMean_, trial_] := Module[
    {saturatedMean = observedMean, saturatedLogLikelihood, fittedLogLikelihood,
     conditioning = Lookup[fam, "Conditioning", None], root, e},
    Which[
      conditioning === "ZeroInflated",
        saturatedMean = If[yObserved == 0., 10.^-12, Max[N[yObserved], 10.^-12]],
      conditioning === "Hurdle" && yObserved == 0.,
        saturatedMean = baseMean,
      conditioning === "Hurdle",
        saturatedMean = If[yObserved <= 1., 10.^-10,
          root = Quiet[Check[FindRoot[
            fam["MeanFunction"][fam["InverseLink"][e],
              geFamilyParameters[fam, phi], trial] == observedMean,
            {e, Log[Max[N[yObserved], .5]]}], $Failed]];
          If[root === $Failed, Max[N[yObserved], 10.^-12],
            fam["InverseLink"][e /. root]]],
      True, saturatedMean = First@geSafeMean[fam, {observedMean}]
    ];
    saturatedLogLikelihood = geLogDensity[fam, yObserved, saturatedMean,
      phi, 1., trial];
    fittedLogLikelihood = geLogDensity[fam, yObserved, baseMean, phi, 1., trial];
    If[!geFiniteRealQ[saturatedLogLikelihood] ||
        !geFiniteRealQ[fittedLogLikelihood], 0.,
      Max[0., 2. (saturatedLogLikelihood - fittedLogLikelihood)]]
  ];
  Switch[ToLowerCase[ToString[type]],
    "response", N[raw],
    "pearson", N[Sqrt[weights] raw/Sqrt[variance]],
    "working", N[raw/dmu],
    "deviance",
      unitDeviance = MapThread[Switch[fam["Family"],
        "Gaussian", (#1 - #2)^2,
        "Poisson", If[#1 == 0., 2. #2, 2. (#1 Log[#1/#2] - (#1 - #2))],
        "Binomial", With[{total = #3, success = #1}, 2. (
          If[success == 0., 0., success Log[success/(total #2)]] +
          If[success == total, 0., (total - success) Log[(total - success)/
            (total*(1. - #2))]])],
        "Gamma", 2. ((#1 - #2)/#2 - Log[#1/#2]),
        "InverseGaussian", (#1 - #2)^2/(#1 #2^2),
        _, advancedUnitDeviance[#1, #2, #4, #3]] &,
        {y, geSafeMean[fam, mu], trials, responseMean}];
      N[Sign[raw]*Sqrt[weights*unitDeviance]],
    _, Failure["UnknownResidualType", <|"Type" -> type|>]]
];

gePredictLinearPredictor[beta_List, x_, offset_: 0., z_: Automatic,
    u_: Automatic, lambda_: Automatic] := Module[{n = First[Dimensions[x]], off, eta},
  off = geOffsetValues[offset, n]; If[FailureQ[off], Return[off]];
  eta = N[SparseArray[N[x]].N[beta] + off];
  If[z =!= Automatic && u =!= Automatic && lambda =!= Automatic,
    eta += N[SparseArray[N[z]].SparseArray[N[lambda]].N[u]]];
  eta
];

gePredictResponse[beta_List, x_, family_, offset_: 0., z_: Automatic,
    u_: Automatic, lambda_: Automatic] := Module[{fam = geResolveFamily[family], eta},
  If[AssociationQ[family] && KeyExistsQ[family, "VarianceFunction"], fam = family];
  If[FailureQ[fam], Return[fam]];
  eta = gePredictLinearPredictor[beta, x, offset, z, u, lambda];
  If[FailureQ[eta], eta, geInverseLinkValues[fam, eta]]
];

End[];

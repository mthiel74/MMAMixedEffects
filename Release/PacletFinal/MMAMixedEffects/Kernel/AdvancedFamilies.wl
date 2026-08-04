(* ::Package:: *)

(*
  Package-private advanced response-family registry.

  The parameterizations follow glmmTMB where there is an established
  convention.  In particular, NegativeBinomial1 has

      Var[Y] = mu (1 + phi),

  NegativeBinomial2 has Var[Y] = mu (1 + mu/theta), and
  NegativeBinomial12 has Var[Y] = mu (1 + phi + mu/psi).

  Every advertised density below includes its normalizing constant.  The
  registry is deliberately independent of parsing and fitted-model policy;
  it can be joined to the association returned by geResolveFamily.
*)

Begin["MMAMixedEffects`Private`"];

ClearAll[
  afFiniteRealQ, afPositiveQ, afIntegerCountQ, afLogistic,
  afLog1p, afLog1m, afLog1mExp, afLogSumExp2,
  afLogRisingFactorial, afCentralFirst, afCentralSecond,
  afCanonicalFamilyName, afAdvancedFamilyNames, afLinkDefinition,
  afParameterValue, afNormalizeParameters, afParameterTransforms,
  afSetPrimaryDispersion,
  afMakeFamily, afResolveAdvancedFamily, afFamilyRegistry,
  afNegativeBinomialSize, afNegativeBinomialLogPMF,
  afNegativeBinomialRandomVariate, afPoissonFamily,
  afBaseCountFamilyQ, afZeroInflatedFamily, afHurdleFamily,
  afPositiveCountRandomVariate, afFamilyLogDensity,
  afFamilyMean, afFamilyVariance, afFamilyRandomVariate
];

afFiniteRealQ[x_] := Quiet[TrueQ[NumericQ[N[x]] && Im[N[x]] == 0 &&
    -Infinity < N[x] < Infinity]];
afPositiveQ[x_] := afFiniteRealQ[x] && TrueQ[N[x] > 0.];
afIntegerCountQ[x_] := afFiniteRealQ[x] && TrueQ[N[x] >= 0.] &&
  TrueQ[Abs[N[x] - Round[N[x]]] < 10.^-10];

afLogistic[x_?afFiniteRealQ] := If[x >= 0., 1./(1. + Exp[-x]),
  With[{z = Exp[x]}, z/(1. + z)]];
(* Stable elementary log transforms.  The short Taylor branch avoids losing
   all low-order bits in the Poisson limits of NB1/NB2. *)
afLog1p[x_?afFiniteRealQ] := If[Abs[N[x]] < 10.^-4,
  With[{z = N[x]}, z - z^2/2. + z^3/3. - z^4/4. + z^5/5.],
  Log[1. + x]];
afLog1m[p_?afFiniteRealQ] := afLog1p[-p];
(* For x<=0, 1-exp(x)=2 exp(x/2) sinh(-x/2); the second branch is stable
   when x is close to zero, where direct subtraction catastrophically
   cancels. *)
afLog1mExp[x_?afFiniteRealQ] := Which[
  x > 0., Indeterminate,
  x == 0., -Infinity,
  x < Log[.5], Log[1. - Exp[x]],
  True, Log[2. Sinh[-x/2.]] + x/2.
];
afLogSumExp2[a_, b_] := Which[
  a === -Infinity, b,
  b === -Infinity, a,
  !afFiniteRealQ[a] || !afFiniteRealQ[b], Indeterminate,
  True, Max[a, b] + Log[Exp[a - Max[a, b]] + Exp[b - Max[a, b]]]
];

(* Numerical fallbacks are used only for curvature of parameterizations in
   which the negative-binomial size itself depends on the mean.  Densities,
   links, support, means, and all normalizing constants remain analytic. *)
afCentralFirst[f_, x_?afFiniteRealQ] := Module[{h = 10.^-5 Max[1., Abs[N[x]]]},
  If[x > 0., h = Min[h, N[x]/4.]];
  (f[N[x] + h] - f[N[x] - h])/(2. h)
];
afCentralSecond[f_, x_?afFiniteRealQ] := Module[{h = 3. 10.^-4 Max[1., Abs[N[x]]]},
  If[x > 0., h = Min[h, N[x]/4.]];
  (f[N[x] + h] - 2. f[N[x]] + f[N[x] - h])/h^2
];

afLogRisingFactorial[size_?afPositiveQ, y_Integer] /; y >= 0 := Which[
  y == 0, 0.,
  y <= 64, Total[Log[N[size] + Range[0, y - 1]]],
  True, LogGamma[N[size] + y] - LogGamma[N[size]]
];

afCanonicalFamilyName[name_] := Switch[
  StringReplace[ToLowerCase[ToString[Unevaluated[name], InputForm]],
    {"\"" -> "", "_" -> "", "-" -> "", " " -> ""}],
  "negativebinomial1" | "nbinom1" | "nb1", "NegativeBinomial1",
  "negativebinomial2" | "nbinom2" | "nb2" | "negativebinomial",
    "NegativeBinomial2",
  "negativebinomial12" | "nbinom12" | "nb12", "NegativeBinomial12",
  "beta", "Beta",
  "betabinomial", "BetaBinomial",
  "lognormal", "LogNormal",
  "studentt" | "student" | "tfamily", "StudentT",
  "poisson", "Poisson",
  _, Missing["UnknownFamily", name]
];

afAdvancedFamilyNames[] := {
  "NegativeBinomial1", "NegativeBinomial2", "NegativeBinomial12",
  "Beta", "BetaBinomial", "LogNormal", "StudentT"
};

(* Standalone exact links.  Keeping the same keys as geLinkDefinition makes
   advanced-family associations directly consumable by GeneralizedEngine. *)
afLinkDefinition[spec_] := Switch[
  StringReplace[ToLowerCase[ToString[Unevaluated[spec], InputForm]], "\"" -> ""],
  "identity" | "identitylink",
    <|"Name" -> "Identity", "Link" -> Function[{m}, m],
      "LinkDerivative" -> Function[{m}, 1.],
      "InverseLink" -> Function[{e}, e],
      "InverseLinkDerivative" -> Function[{e}, 1.],
      "InverseLinkSecondDerivative" -> Function[{e}, 0.]|>,
  "log" | "loglink",
    <|"Name" -> "Log", "Link" -> Function[{m}, Log[m]],
      "LinkDerivative" -> Function[{m}, 1./m],
      "InverseLink" -> Function[{e}, Exp[e]],
      "InverseLinkDerivative" -> Function[{e}, Exp[e]],
      "InverseLinkSecondDerivative" -> Function[{e}, Exp[e]]|>,
  "logit" | "logitlink",
    <|"Name" -> "Logit", "Link" -> Function[{m}, Log[m/(1. - m)]],
      "LinkDerivative" -> Function[{m}, 1./(m*(1. - m))],
      "InverseLink" -> Function[{e}, afLogistic[e]],
      "InverseLinkDerivative" -> Function[{e}, With[{m = afLogistic[e]}, m*(1. - m)]],
      "InverseLinkSecondDerivative" -> Function[{e}, With[{m = afLogistic[e]},
        m*(1. - m)*(1. - 2. m)]]|>,
  _, If[AssociationQ[spec] && NameQ["MMAMixedEffects`Private`geLinkDefinition"],
    geLinkDefinition[spec], Failure["UnknownLink", <|"Link" -> spec|>]]
];

afParameterValue[params_Association, key_, default_] := N[Lookup[params, key, default]];
afParameterValue[_, _, default_] := N[default];

afParameterTransforms[name_] := Switch[name,
  "NegativeBinomial1", <|
    "Forward" -> Function[{u}, <|"Dispersion" -> Exp[Lookup[u, "Dispersion", 0.]]|>],
    "Inverse" -> Function[{p}, <|"Dispersion" -> Log[p["Dispersion"]]|>]|>,
  "NegativeBinomial2", <|
    "Forward" -> Function[{u}, <|"Size" -> Exp[Lookup[u, "Size", 0.]]|>],
    "Inverse" -> Function[{p}, <|"Size" -> Log[p["Size"]]|>]|>,
  "NegativeBinomial12", <|
    "Forward" -> Function[{u}, <|"LinearDispersion" -> Exp[Lookup[u, "LinearDispersion", -2.]],
      "QuadraticSize" -> Exp[Lookup[u, "QuadraticSize", 0.]]|>],
    "Inverse" -> Function[{p}, <|"LinearDispersion" -> Log[p["LinearDispersion"]],
      "QuadraticSize" -> Log[p["QuadraticSize"]]|>]|>,
  "Beta" | "BetaBinomial", <|
    "Forward" -> Function[{u}, <|"Precision" -> Exp[Lookup[u, "Precision", 0.]]|>],
    "Inverse" -> Function[{p}, <|"Precision" -> Log[p["Precision"]]|>]|>,
  "LogNormal", <|
    "Forward" -> Function[{u}, <|"StandardDeviation" -> Exp[Lookup[u, "StandardDeviation", 0.]]|>],
    "Inverse" -> Function[{p}, <|"StandardDeviation" -> Log[p["StandardDeviation"]]|>]|>,
  "StudentT", <|
    "Forward" -> Function[{u}, <|"Scale" -> Exp[Lookup[u, "Scale", 0.]],
      "DegreesOfFreedom" -> 1. + Exp[Lookup[u, "DegreesOfFreedom", Log[3.]]]|>],
    "Inverse" -> Function[{p}, <|"Scale" -> Log[p["Scale"]],
      "DegreesOfFreedom" -> Log[p["DegreesOfFreedom"] - 1.]|>]|>,
  _, <|"Forward" -> Identity, "Inverse" -> Identity|>
];

afNormalizeParameters[name_, spec_: Automatic] := Module[
  {defaults, supplied, automaticSecondary},
  defaults = Switch[name,
    "NegativeBinomial1", <|"Dispersion" -> 1.|>,
    "NegativeBinomial2", <|"Size" -> 1.|>,
    "NegativeBinomial12", <|"LinearDispersion" -> .25, "QuadraticSize" -> 2.|>,
    "Beta" | "BetaBinomial", <|"Precision" -> 10.|>,
    "LogNormal", <|"StandardDeviation" -> 1.|>,
    "StudentT", <|"Scale" -> 1., "DegreesOfFreedom" -> 4.|>,
    "Poisson", <||>, _, Return[Failure["UnknownFamily", <|"Family" -> name|>]]];
  supplied = Which[
    spec === Automatic || spec === None, <||>,
    AssociationQ[spec], spec,
    afPositiveQ[spec], Association[First[Keys[defaults]] -> N[spec]],
    True, Return[Failure["InvalidFamilyParameters", <|"Family" -> name,
      "Parameters" -> spec|>]]];
  automaticSecondary = Switch[name,
    "NegativeBinomial12", Select[{"QuadraticSize"},
      Lookup[supplied, #, Missing["NotSupplied"]] === Automatic &],
    "StudentT", Select[{"DegreesOfFreedom"},
      Lookup[supplied, #, Missing["NotSupplied"]] === Automatic &],
    _, {}];
  If[automaticSecondary =!= {},
    Return[Failure["AutomaticAncillaryParameterNotSupported", <|
      "Family" -> name, "Parameters" -> automaticSecondary,
      "Resolution" -> "Supply explicit positive numeric values."|>]]];
  Join[defaults, supplied]
];

(* Map the scalar dispersion slot used by GeneralizedEngine to the primary
   positive ancillary parameter, while retaining additional family-specific
   parameters (for example the quadratic size in NegativeBinomial12). *)
afSetPrimaryDispersion[params_Association, name_, dispersion_] := Switch[name,
  "NegativeBinomial1", Join[params, <|"Dispersion" -> N[dispersion]|>],
  "NegativeBinomial2", Join[params, <|"Size" -> N[dispersion]|>],
  "NegativeBinomial12", Join[params, <|"LinearDispersion" -> N[dispersion]|>],
  "Beta" | "BetaBinomial", Join[params, <|"Precision" -> N[dispersion]|>],
  "LogNormal", Join[params, <|"StandardDeviation" -> N[dispersion]|>],
  "StudentT", Join[params, <|"Scale" -> N[dispersion]|>],
  _, params
];

afNegativeBinomialSize["NegativeBinomial1", mu_, params_] :=
  mu/afParameterValue[params, "Dispersion", 1.];
afNegativeBinomialSize["NegativeBinomial2", mu_, params_] :=
  afParameterValue[params, "Size", 1.];
afNegativeBinomialSize["NegativeBinomial12", mu_, params_] :=
  mu/(afParameterValue[params, "LinearDispersion", .25] +
    mu/afParameterValue[params, "QuadraticSize", 2.]);

afNegativeBinomialLogPMF[y_, mu_, size_] := If[
  !afIntegerCountQ[y] || !afPositiveQ[mu] || !afPositiveQ[size], -Infinity,
  With[{k = Round[y], logOnePlus = afLog1p[mu/size]},
    afLogRisingFactorial[size, k] - LogGamma[k + 1.] -
      size*logOnePlus + k*(Log[mu] - Log[size] - logOnePlus)]
];

afNegativeBinomialRandomVariate[mu_, size_] :=
  RandomVariate[NegativeBinomialDistribution[size, size/(size + mu)]];

afMakeFamily[name_, requestedLink_: Automatic, parameterSpec_: Automatic] := Module[
  {params = afNormalizeParameters[name, parameterSpec], defaultLink, link,
   support, logDensity, variance, first, second, simulator, validator},
  If[FailureQ[params], Return[params]];
  defaultLink = Switch[name, "Beta" | "BetaBinomial", "Logit",
    "StudentT", "Identity", _, "Log"];
  link = afLinkDefinition[If[requestedLink === Automatic, defaultLink, requestedLink]];
  If[FailureQ[link], Return[link]];
  support = Switch[name,
    "NegativeBinomial1" | "NegativeBinomial2" | "NegativeBinomial12",
      Function[{y, trials}, afIntegerCountQ[y]],
    "Beta", Function[{y, trials}, afFiniteRealQ[y] && 0. < N[y] < 1.],
    "BetaBinomial", Function[{y, trials}, afIntegerCountQ[y] &&
      afIntegerCountQ[trials] && 1 <= trials && y <= trials],
    "LogNormal", Function[{y, trials}, afPositiveQ[y]],
    "StudentT", Function[{y, trials}, afFiniteRealQ[y]]];
  validator = Switch[name,
    "NegativeBinomial1", Function[{p}, afPositiveQ[p["Dispersion"]]],
    "NegativeBinomial2", Function[{p}, afPositiveQ[p["Size"]]],
    "NegativeBinomial12", Function[{p}, afPositiveQ[p["LinearDispersion"]] &&
      afPositiveQ[p["QuadraticSize"]]],
    "Beta" | "BetaBinomial", Function[{p}, afPositiveQ[p["Precision"]]],
    "LogNormal", Function[{p}, afPositiveQ[p["StandardDeviation"]]],
    "StudentT", Function[{p}, afPositiveQ[p["Scale"]] &&
      afFiniteRealQ[p["DegreesOfFreedom"]] && p["DegreesOfFreedom"] > 1.]];
  If[!TrueQ[validator[params]],
    Return[Failure["InvalidFamilyParameters", <|"Family" -> name,
      "Parameters" -> params|>]]];

  logDensity = Switch[name,
    "NegativeBinomial1" | "NegativeBinomial2" | "NegativeBinomial12",
      Function[{y, mu, p, trials}, afNegativeBinomialLogPMF[y, mu,
        afNegativeBinomialSize[name, mu, p]]],
    "Beta", Function[{y, mu, p, trials}, Module[{q = p["Precision"], a, b},
      If[!(afFiniteRealQ[mu] && 0. < mu < 1. && 0. < y < 1.), Return[-Infinity]];
      a = mu q; b = (1. - mu) q;
      LogGamma[q] - LogGamma[a] - LogGamma[b] +
        (a - 1.) Log[y] + (b - 1.) Log[1. - y]]],
    "BetaBinomial", Function[{y, mu, p, trials}, Module[{q = p["Precision"], a, b},
      If[!(afFiniteRealQ[mu] && 0. < mu < 1. && afIntegerCountQ[y] &&
          afIntegerCountQ[trials] && trials >= 1 && y <= trials), Return[-Infinity]];
      a = mu q; b = (1. - mu) q;
      LogGamma[trials + 1.] - LogGamma[y + 1.] - LogGamma[trials - y + 1.] +
        LogGamma[y + a] + LogGamma[trials - y + b] - LogGamma[trials + q] -
        LogGamma[a] - LogGamma[b] + LogGamma[q]]],
    "LogNormal", Function[{y, mu, p, trials}, Module[{sd = p["StandardDeviation"],
        logVariance, logMean},
      If[!afPositiveQ[y] || !afPositiveQ[mu], Return[-Infinity]];
      logVariance = Log[1. + (sd/mu)^2]; logMean = Log[mu] - logVariance/2.;
      -.5 Log[2. Pi logVariance] - Log[y] -
        (Log[y] - logMean)^2/(2. logVariance)]],
    "StudentT", Function[{y, mu, p, trials}, Module[{s = p["Scale"],
        nu = p["DegreesOfFreedom"], d = y - mu},
      If[!afFiniteRealQ[y] || !afFiniteRealQ[mu], Return[-Infinity]];
      LogGamma[(nu + 1.)/2.] - LogGamma[nu/2.] - .5 Log[nu Pi] - Log[s] -
        ((nu + 1.)/2.) Log[1. + d^2/(nu s^2)]]]
  ];

  variance = Switch[name,
    "NegativeBinomial1", Function[{mu, p, trials}, mu*(1. + p["Dispersion"])],
    "NegativeBinomial2", Function[{mu, p, trials}, mu*(1. + mu/p["Size"])],
    "NegativeBinomial12", Function[{mu, p, trials}, mu*(1. +
      p["LinearDispersion"] + mu/p["QuadraticSize"])],
    "Beta", Function[{mu, p, trials}, mu*(1. - mu)/(p["Precision"] + 1.)],
    "BetaBinomial", Function[{mu, p, trials}, mu*(1. - mu)*trials*
      (p["Precision"] + trials)/(p["Precision"] + 1.)],
    "LogNormal", Function[{mu, p, trials}, p["StandardDeviation"]^2],
    "StudentT", Function[{mu, p, trials}, If[p["DegreesOfFreedom"] > 2.,
      p["Scale"]^2*p["DegreesOfFreedom"]/(p["DegreesOfFreedom"] - 2.), Infinity]]
  ];

  first = Switch[name,
    "NegativeBinomial2", Function[{y, mu, dispersion, trials}, Module[{r = dispersion},
      (r + y)/(r + mu) - y/mu]],
    "Beta", Function[{y, mu, dispersion, trials}, Module[{q = dispersion},
      q*(PolyGamma[0, mu*q] - PolyGamma[0, (1. - mu)*q] - Log[y] + Log[1. - y])]],
    "BetaBinomial", Function[{y, mu, dispersion, trials}, Module[{q = dispersion},
      -q (PolyGamma[0, y + mu q] - PolyGamma[0, trials - y + (1. - mu) q] -
        PolyGamma[0, mu q] + PolyGamma[0, (1. - mu) q])]],
    "StudentT", Function[{y, mu, dispersion, trials}, Module[{s = dispersion,
        nu = params["DegreesOfFreedom"], d = mu - y},
      (nu + 1.) d/(nu s^2 + d^2)]],
    _, Function[{y, mu, dispersion, trials}, afCentralFirst[
      Function[{m}, -logDensity[y, m,
        afSetPrimaryDispersion[params, name, dispersion], trials]], mu]]
  ];
  second = Switch[name,
    "NegativeBinomial2", Function[{y, mu, dispersion, trials}, Module[{r = dispersion},
      y/mu^2 - (r + y)/(r + mu)^2]],
    "Beta", Function[{y, mu, dispersion, trials}, Module[{q = dispersion},
      q^2 (PolyGamma[1, mu q] + PolyGamma[1, (1. - mu) q])]],
    "BetaBinomial", Function[{y, mu, dispersion, trials}, Module[{q = dispersion},
      -q^2 (PolyGamma[1, y + mu q] + PolyGamma[1, trials - y + (1. - mu) q] -
        PolyGamma[1, mu q] - PolyGamma[1, (1. - mu) q])]],
    "StudentT", Function[{y, mu, dispersion, trials}, Module[{s = dispersion,
        nu = params["DegreesOfFreedom"], d = mu - y},
      (nu + 1.) (nu s^2 - d^2)/(nu s^2 + d^2)^2]],
    _, Function[{y, mu, dispersion, trials}, afCentralSecond[
      Function[{m}, -logDensity[y, m,
        afSetPrimaryDispersion[params, name, dispersion], trials]], mu]]
  ];

  simulator = Switch[name,
    "NegativeBinomial1" | "NegativeBinomial2" | "NegativeBinomial12",
      Function[{mu, p, trials}, afNegativeBinomialRandomVariate[mu,
        afNegativeBinomialSize[name, mu, p]]],
    "Beta", Function[{mu, p, trials}, RandomVariate[
      BetaDistribution[mu p["Precision"], (1. - mu) p["Precision"]]]],
    "BetaBinomial", Function[{mu, p, trials}, Module[{prob = RandomVariate[
        BetaDistribution[mu p["Precision"], (1. - mu) p["Precision"]]]},
      RandomVariate[BinomialDistribution[trials, prob]]]],
    "LogNormal", Function[{mu, p, trials}, Module[{sd = p["StandardDeviation"], lv},
      lv = Log[1. + (sd/mu)^2]; RandomVariate[
        LogNormalDistribution[Log[mu] - lv/2., Sqrt[lv]]]]],
    "StudentT", Function[{mu, p, trials}, mu + p["Scale"] RandomVariate[
      StudentTDistribution[p["DegreesOfFreedom"]]]]
  ];

  Join[<|
    "Family" -> name, "DefaultLink" -> defaultLink,
    "Parameters" -> params, "ParameterDefaults" -> afNormalizeParameters[name],
    "ParameterTransforms" -> afParameterTransforms[name],
    "ParameterValidator" -> validator,
    "SupportQ" -> support, "MeanDomainQ" -> Switch[name,
      "Beta" | "BetaBinomial", Function[{m}, afFiniteRealQ[m] && 0. < m < 1.],
      "StudentT", Function[{m}, afFiniteRealQ[m]], _, Function[{m}, afPositiveQ[m]]],
    "MeanFunction" -> Function[{mu, p, trials}, mu],
    "ParameterizedVarianceFunction" -> variance,
    "VarianceFunction" -> Function[{mu}, variance[mu, params, 1]],
    "LogDensityFunction" -> logDensity,
    "NegativeLogDensityFirstDerivative" -> first,
    "NegativeLogDensitySecondDerivative" -> second,
    "RandomVariateFunction" -> simulator,
    "DispersionEstimated" -> True,
    "DispersionRole" -> Switch[name,
      "NegativeBinomial1", "LinearOverdispersion",
      "NegativeBinomial2", "NegativeBinomialSize",
      "NegativeBinomial12", "LinearOverdispersion",
      "Beta" | "BetaBinomial", "Precision",
      "LogNormal", "DataScaleStandardDeviation",
      "StudentT", "Scale"],
    "DispersionParameter" -> Switch[name,
      "NegativeBinomial1", "Dispersion", "NegativeBinomial2", "Size",
      "NegativeBinomial12", "LinearDispersion",
      "Beta" | "BetaBinomial", "Precision",
      "LogNormal", "StandardDeviation", "StudentT", "Scale"],
    "VarianceIncludesDispersion" -> True, "SeparateScaleParameter" -> False,
    "UseExactLikelihoodDerivatives" -> True,
    "WeightInterpretation" -> "Frequency", "OffsetScale" -> "LinearPredictor",
    "NormalizedDensity" -> True,
    "SourceConvention" -> "glmmTMB"
  |>, link]
];

afPoissonFamily[requestedLink_: Automatic] := Module[{link = afLinkDefinition[
    If[requestedLink === Automatic, "Log", requestedLink]]},
  If[FailureQ[link], Return[link]];
  Join[<|"Family" -> "Poisson", "DefaultLink" -> "Log", "Parameters" -> <||>,
    "ParameterDefaults" -> <||>, "SupportQ" -> Function[{y, trials}, afIntegerCountQ[y]],
    "MeanDomainQ" -> Function[{m}, afPositiveQ[m]],
    "MeanFunction" -> Function[{mu, p, trials}, mu],
    "ParameterizedVarianceFunction" -> Function[{mu, p, trials}, mu],
    "VarianceFunction" -> Function[{mu}, mu],
    "LogDensityFunction" -> Function[{y, mu, p, trials}, If[
      afIntegerCountQ[y] && afPositiveQ[mu], y Log[mu] - mu - LogGamma[y + 1.], -Infinity]],
    "NegativeLogDensityFirstDerivative" -> Function[{y, mu, dispersion, trials}, 1. - y/mu],
    "NegativeLogDensitySecondDerivative" -> Function[{y, mu, dispersion, trials}, y/mu^2],
    "RandomVariateFunction" -> Function[{mu, p, trials}, RandomVariate[PoissonDistribution[mu]]],
    "DispersionEstimated" -> False, "DispersionRole" -> "None",
    "VarianceIncludesDispersion" -> False, "SeparateScaleParameter" -> False,
    "UseExactLikelihoodDerivatives" -> False,
    "WeightInterpretation" -> "Frequency", "OffsetScale" -> "LinearPredictor",
    "NormalizedDensity" -> True|>, link]
];

afResolveAdvancedFamily[spec_, requestedLink_: Automatic] := Module[
  {name, params = Automatic, link = requestedLink},
  If[AssociationQ[spec] && KeyExistsQ[spec, "LogDensityFunction"], Return[spec]];
  If[AssociationQ[spec],
    name = afCanonicalFamilyName[Lookup[spec, "Family", Missing[]]];
    params = Lookup[spec, "Parameters", KeyDrop[spec, {"Family", "Link"}]];
    If[link === Automatic, link = Lookup[spec, "Link", Automatic]],
    name = afCanonicalFamilyName[spec]];
  If[MissingQ[name], Return[Failure["UnknownFamily", <|"Family" -> spec|>]]];
  If[name === "Poisson", afPoissonFamily[link], afMakeFamily[name, link, params]]
];

afFamilyRegistry[] := AssociationMap[afResolveAdvancedFamily, afAdvancedFamilyNames[]];

afBaseCountFamilyQ[family_Association] := MemberQ[
  {"Poisson", "NegativeBinomial1", "NegativeBinomial2", "NegativeBinomial12"},
  Lookup[family, "Family", None]];

afZeroInflatedFamily[baseSpec_, probability_: .1] := Module[
  {base = afResolveAdvancedFamily[baseSpec], pi = N[probability], baseParams,
   logDensity, simulator, variance},
  If[FailureQ[base] || !afBaseCountFamilyQ[base] ||
      !TrueQ[afFiniteRealQ[pi] && 0. <= pi < 1.],
    Return[Failure["InvalidZeroInflatedFamily", <|"BaseFamily" -> baseSpec,
      "ZeroProbability" -> probability|>]]];
  baseParams = base["Parameters"];
  logDensity = Function[{y, mu, p, trials}, Module[{z = Lookup[p, "ZeroProbability", pi], l},
    If[!TrueQ[afFiniteRealQ[z] && 0. <= z < 1.], Return[-Infinity]];
    l = base["LogDensityFunction"][y, mu, KeyDrop[p, "ZeroProbability"], trials];
    If[y == 0, afLogSumExp2[Log[z], afLog1m[z] + l], afLog1m[z] + l]]];
  variance = Function[{mu, p, trials}, Module[{z = Lookup[p, "ZeroProbability", pi],
      bp = KeyDrop[p, "ZeroProbability"], v},
    v = base["ParameterizedVarianceFunction"][mu, bp, trials];
    (1. - z) v + z (1. - z) mu^2]];
  simulator = Function[{mu, p, trials}, If[
    RandomReal[] < Lookup[p, "ZeroProbability", pi], 0,
    base["RandomVariateFunction"][mu, KeyDrop[p, "ZeroProbability"], trials]]];
  Join[base, <|
    "Family" -> ("ZeroInflated" <> base["Family"]), "BaseFamily" -> base,
    "Parameters" -> Join[baseParams, <|"ZeroProbability" -> pi|>],
    "ParameterDefaults" -> Join[base["ParameterDefaults"], <|"ZeroProbability" -> pi|>],
    "ParameterTransforms" -> <|
      "BaseTransforms" -> base["ParameterTransforms"],
      "ForwardZeroProbability" -> Function[{x}, afLogistic[x]],
      "InverseZeroProbability" -> Function[{p}, Log[p/(1. - p)]]|>,
    "SupportQ" -> base["SupportQ"], "LogDensityFunction" -> logDensity,
    "MeanFunction" -> Function[{mu, p, trials},
      (1. - Lookup[p, "ZeroProbability", pi]) mu],
    "ParameterizedVarianceFunction" -> variance,
    "VarianceFunction" -> Function[{mu}, variance[mu,
      Join[baseParams, <|"ZeroProbability" -> pi|>], 1]],
    "NegativeLogDensityFirstDerivative" -> Function[{y, mu, dispersion, trials},
      afCentralFirst[Function[{m}, -logDensity[y, m,
        Join[afSetPrimaryDispersion[baseParams, base["Family"], dispersion],
          <|"ZeroProbability" -> pi|>], trials]], mu]],
    "NegativeLogDensitySecondDerivative" -> Function[{y, mu, dispersion, trials},
      afCentralSecond[Function[{m}, -logDensity[y, m,
        Join[afSetPrimaryDispersion[baseParams, base["Family"], dispersion],
          <|"ZeroProbability" -> pi|>], trials]], mu]],
    "RandomVariateFunction" -> simulator,
    "UseExactLikelihoodDerivatives" -> True,
    "MarginalMeanDiffersFromConditionalMean" -> True,
    "NormalizedDensity" -> True,
    "Conditioning" -> "ZeroInflated"
  |>]
];

afPositiveCountRandomVariate[base_Association, mu_, params_, trials_] := Module[{x = 0},
  While[x == 0, x = base["RandomVariateFunction"][mu, params, trials]];
  x
];

afHurdleFamily[baseSpec_, probability_: .1] := Module[
  {base = afResolveAdvancedFamily[baseSpec], pi = N[probability], baseParams,
   logDensity, simulator, variance},
  If[FailureQ[base] || !afBaseCountFamilyQ[base] ||
      !TrueQ[afFiniteRealQ[pi] && 0. <= pi < 1.],
    Return[Failure["InvalidHurdleFamily", <|"BaseFamily" -> baseSpec,
      "ZeroProbability" -> probability|>]]];
  baseParams = base["Parameters"];
  logDensity = Function[{y, mu, p, trials}, Module[{z = Lookup[p, "ZeroProbability", pi],
      bp = KeyDrop[p, "ZeroProbability"], l0},
    If[!TrueQ[afFiniteRealQ[z] && 0. <= z < 1.] ||
        !TrueQ[base["SupportQ"][y, trials]], Return[-Infinity]];
    If[y == 0, If[z == 0., -Infinity, Log[z]],
      l0 = base["LogDensityFunction"][0, mu, bp, trials];
      afLog1m[z] + base["LogDensityFunction"][y, mu, bp, trials] -
        afLog1mExp[l0]]]];
  variance = Function[{mu, p, trials}, Module[{z = Lookup[p, "ZeroProbability", pi],
      bp = KeyDrop[p, "ZeroProbability"], l0, nonzeroProbability, v,
      positiveMean, positiveSecond, mean},
    l0 = base["LogDensityFunction"][0, mu, bp, trials];
    nonzeroProbability = Exp[afLog1mExp[l0]];
    v = base["ParameterizedVarianceFunction"][mu, bp, trials];
    positiveMean = mu/nonzeroProbability;
    positiveSecond = (v + mu^2)/nonzeroProbability;
    mean = (1. - z) positiveMean;
    (1. - z) positiveSecond - mean^2]];
  simulator = Function[{mu, p, trials}, Module[{bp = KeyDrop[p, "ZeroProbability"]},
    If[RandomReal[] < Lookup[p, "ZeroProbability", pi], 0,
      afPositiveCountRandomVariate[base, mu, bp, trials]]]];
  Join[base, <|
    "Family" -> ("Hurdle" <> base["Family"]), "BaseFamily" -> base,
    "Parameters" -> Join[baseParams, <|"ZeroProbability" -> pi|>],
    "ParameterDefaults" -> Join[base["ParameterDefaults"], <|"ZeroProbability" -> pi|>],
    "ParameterTransforms" -> <|
      "BaseTransforms" -> base["ParameterTransforms"],
      "ForwardZeroProbability" -> Function[{x}, afLogistic[x]],
      "InverseZeroProbability" -> Function[{p}, Log[p/(1. - p)]]|>,
    "SupportQ" -> base["SupportQ"], "LogDensityFunction" -> logDensity,
    "MeanFunction" -> Function[{mu, p, trials}, Module[
      {bp = KeyDrop[p, "ZeroProbability"], l0, nonzeroProbability},
      l0 = base["LogDensityFunction"][0, mu, bp, trials];
      nonzeroProbability = Exp[afLog1mExp[l0]];
      (1. - Lookup[p, "ZeroProbability", pi]) mu/nonzeroProbability]],
    "ParameterizedVarianceFunction" -> variance,
    "VarianceFunction" -> Function[{mu}, variance[mu,
      Join[baseParams, <|"ZeroProbability" -> pi|>], 1]],
    "NegativeLogDensityFirstDerivative" -> Function[{y, mu, dispersion, trials},
      afCentralFirst[Function[{m}, -logDensity[y, m,
        Join[afSetPrimaryDispersion[baseParams, base["Family"], dispersion],
          <|"ZeroProbability" -> pi|>], trials]], mu]],
    "NegativeLogDensitySecondDerivative" -> Function[{y, mu, dispersion, trials},
      afCentralSecond[Function[{m}, -logDensity[y, m,
        Join[afSetPrimaryDispersion[baseParams, base["Family"], dispersion],
          <|"ZeroProbability" -> pi|>], trials]], mu]],
    "RandomVariateFunction" -> simulator,
    "UseExactLikelihoodDerivatives" -> True,
    "MarginalMeanDiffersFromConditionalMean" -> True,
    "NormalizedDensity" -> True,
    "Conditioning" -> "Hurdle"
  |>]
];

afFamilyLogDensity[family_Association, y_, mu_, params_: Automatic, trials_: 1] :=
  family["LogDensityFunction"][y, mu,
    If[params === Automatic, family["Parameters"], params], trials];
afFamilyMean[family_Association, mu_, params_: Automatic, trials_: 1] :=
  family["MeanFunction"][mu, If[params === Automatic, family["Parameters"], params], trials];
afFamilyVariance[family_Association, mu_, params_: Automatic, trials_: 1] :=
  family["ParameterizedVarianceFunction"][mu,
    If[params === Automatic, family["Parameters"], params], trials];
afFamilyRandomVariate[family_Association, mu_, params_: Automatic, trials_: 1] :=
  family["RandomVariateFunction"][mu,
    If[params === Automatic, family["Parameters"], params], trials];

End[];

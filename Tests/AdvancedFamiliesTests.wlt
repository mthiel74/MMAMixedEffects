(* Advanced response-family verification.  Each check is deterministic except
   for simulation-moment checks, which use a fixed seed and generous Monte
   Carlo tolerances. *)

Get[FileNameJoin[{DirectoryName[$TestFileName], "..", "Kernel", "AdvancedFamilies.wl"}]];
Get[FileNameJoin[{DirectoryName[$TestFileName], "..", "Kernel", "GeneralizedEngine.wl"}]];
Begin["MMAMixedEffects`Private`"];

VerificationTest[
  Sort[afAdvancedFamilyNames[]],
  Sort[{"NegativeBinomial1", "NegativeBinomial2", "NegativeBinomial12",
    "Beta", "BetaBinomial", "LogNormal", "StudentT"}],
  TestID -> "advanced-registry-advertises-only-implemented-families"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial2"], mu = 2.3, r = 4.2},
    Abs[Exp[afFamilyLogDensity[f, 3, mu, <|"Size" -> r|>]] -
      PDF[NegativeBinomialDistribution[r, r/(r + mu)], 3]] < 10^-12],
  True, TestID -> "nb2-density-matches-wolfram-distribution"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial1"], mu = 3.1,
      p = <|"Dispersion" -> .7|>},
    Abs[Total[Exp[afFamilyLogDensity[f, #, mu, p]] & /@ Range[0, 300]] - 1.] < 10^-11],
  True, TestID -> "nb1-density-normalizes"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial12"], mu = 2.8,
      p = <|"LinearDispersion" -> .4, "QuadraticSize" -> 3.2|>},
    Abs[Total[Exp[afFamilyLogDensity[f, #, mu, p]] & /@ Range[0, 400]] - 1.] < 10^-11],
  True, TestID -> "nb12-density-normalizes"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial12"], mu = 4.1,
      p = <|"LinearDispersion" -> .3, "QuadraticSize" -> 2.2|>},
    Abs[afFamilyVariance[f, mu, p] - mu (1. + .3 + mu/2.2)] < 10^-12],
  True, TestID -> "nb12-glmmtmb-variance-convention"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["Beta"], mu = .37, q = 8.4, y = .61},
    Abs[Exp[afFamilyLogDensity[f, y, mu, <|"Precision" -> q|>]] -
      PDF[BetaDistribution[mu q, (1. - mu) q], y]] < 10^-12],
  True, TestID -> "beta-density-matches-wolfram-distribution"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["Beta"], mu = .37, q = 8.4},
    Abs[NIntegrate[Exp[afFamilyLogDensity[f, y, mu, <|"Precision" -> q|>]],
      {y, 0, 1}] - 1.] < 10^-9],
  True, TestID -> "beta-density-integrates-to-one"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["BetaBinomial"], mu = .31,
      p = <|"Precision" -> 6.5|>, n = 12},
    Abs[Total[Exp[afFamilyLogDensity[f, #, mu, p, n]] & /@ Range[0, n]] - 1.] < 10^-12],
  True, TestID -> "beta-binomial-density-normalizes"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["BetaBinomial"], mu = .31,
      p = <|"Precision" -> 6.5|>, n = 12},
    Abs[Sum[k Exp[afFamilyLogDensity[f, k, mu, p, n]], {k, 0, n}] - n mu] < 10^-11],
  True, TestID -> "beta-binomial-exact-mean"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["LogNormal"], mu = 3.2, sd = 1.1,
      lv, lm, y = 2.4}, lv = Log[1. + (sd/mu)^2]; lm = Log[mu] - lv/2.;
    Abs[Exp[afFamilyLogDensity[f, y, mu, <|"StandardDeviation" -> sd|>]] -
      PDF[LogNormalDistribution[lm, Sqrt[lv]], y]] < 10^-12],
  True, TestID -> "lognormal-data-scale-density"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["LogNormal"], mu = 3.2, sd = 1.1,
      lv, lm}, lv = Log[1. + (sd/mu)^2]; lm = Log[mu] - lv/2.;
    Abs[Mean[LogNormalDistribution[lm, Sqrt[lv]]] - mu] < 10^-12 &&
      Abs[Variance[LogNormalDistribution[lm, Sqrt[lv]]] - sd^2] < 10^-12],
  True, TestID -> "lognormal-mean-and-sd-on-data-scale"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["StudentT"], mu = -1.2, s = .8, nu = 7.5,
      y = .3},
    Abs[Exp[afFamilyLogDensity[f, y, mu,
        <|"Scale" -> s, "DegreesOfFreedom" -> nu|>]] -
      PDF[StudentTDistribution[nu], (y - mu)/s]/s] < 10^-12],
  True, TestID -> "student-t-location-scale-density"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["StudentT"], mu = .4, s = 1.3, nu = 6.},
    Abs[afFamilyVariance[f, mu, <|"Scale" -> s, "DegreesOfFreedom" -> nu|>] -
      s^2 nu/(nu - 2.)] < 10^-12],
  True, TestID -> "student-t-variance"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily[<|"Family" -> "Beta",
      "Parameters" -> <|"Precision" -> 5.|>|>], l, x = .27}, l = f["Link"];
    Abs[f["InverseLink"][l[x]] - x] < 10^-12 &&
      Abs[f["LinkDerivative"][x] - 1./(x (1. - x))] < 10^-12],
  True, TestID -> "beta-logit-link-and-derivative"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial2"], eta = .7},
    Abs[f["InverseLinkDerivative"][eta] - Exp[eta]] < 10^-12 &&
      Abs[f["InverseLinkSecondDerivative"][eta] - Exp[eta]] < 10^-12],
  True, TestID -> "count-log-link-derivatives"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial2"], y = 4., mu = 2.3,
      r = 3.7, analytic, numeric},
    analytic = f["NegativeLogDensityFirstDerivative"][y, mu, r, 1];
    numeric = afCentralFirst[Function[{m}, -afFamilyLogDensity[f, y, m,
      <|"Size" -> r|>]], mu];
    Abs[analytic - numeric] < 10^-8],
  True, TestID -> "nb2-mean-score-is-density-derivative"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["Beta"], y = .42, mu = .31,
      q = 7.2, analytic, numeric},
    analytic = f["NegativeLogDensityFirstDerivative"][y, mu, q, 1];
    numeric = afCentralFirst[Function[{m}, -afFamilyLogDensity[f, y, m,
      <|"Precision" -> q|>]], mu];
    Abs[analytic - numeric] < 10^-7],
  True, TestID -> "beta-mean-score-is-density-derivative"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily[<|"Family" -> "StudentT",
      "Parameters" -> <|"Scale" -> 1.2, "DegreesOfFreedom" -> 8.|>|>],
      y = -.4, mu = .6, analytic, numeric},
    analytic = f["NegativeLogDensityFirstDerivative"][y, mu, 1.2, 1];
    numeric = afCentralFirst[Function[{m}, -afFamilyLogDensity[f, y, m]], mu];
    Abs[analytic - numeric] < 10^-8],
  True, TestID -> "student-t-mean-score-uses-configured-df"
]

VerificationTest[
  Module[{tr = afParameterTransforms["NegativeBinomial12"], p, u =
      <|"LinearDispersion" -> -.7, "QuadraticSize" -> 1.2|>},
    p = tr["Forward"][u];
    Max[Abs[Lookup[tr["Inverse"][p], Keys[u]] - Values[u]]] < 10^-12],
  True, TestID -> "positive-parameter-transform-roundtrip"
]

VerificationTest[
  Module[{tr = afParameterTransforms["StudentT"], p},
    p = tr["Forward"][<|"Scale" -> -.2, "DegreesOfFreedom" -> .5|>];
    p["Scale"] > 0 && p["DegreesOfFreedom"] > 1],
  True, TestID -> "student-t-constrained-transform"
]

VerificationTest[
  Module[{f = afZeroInflatedFamily["Poisson", .23], mu = 1.8, p},
    p = f["Parameters"];
    Abs[Total[Exp[afFamilyLogDensity[f, #, mu, p]] & /@ Range[0, 100]] - 1.] < 10^-12],
  True, TestID -> "zero-inflated-poisson-normalizes"
]

VerificationTest[
  Module[{f = afZeroInflatedFamily["NegativeBinomial2", .31], mu = 2.2, p},
    p = Join[f["Parameters"], <|"Size" -> 3.4|>];
    Abs[Total[Exp[afFamilyLogDensity[f, #, mu, p]] & /@ Range[0, 300]] - 1.] < 10^-11],
  True, TestID -> "zero-inflated-nb2-normalizes"
]

VerificationTest[
  Module[{f = afHurdleFamily["Poisson", .19], mu = 2.1, p}, p = f["Parameters"];
    Abs[Total[Exp[afFamilyLogDensity[f, #, mu, p]] & /@ Range[0, 100]] - 1.] < 10^-12],
  True, TestID -> "hurdle-poisson-normalizes"
]

VerificationTest[
  Module[{f = afHurdleFamily["NegativeBinomial1", .26], mu = 2.7, p},
    p = Join[f["Parameters"], <|"Dispersion" -> .8|>];
    Abs[Total[Exp[afFamilyLogDensity[f, #, mu, p]] & /@ Range[0, 400]] - 1.] < 10^-11],
  True, TestID -> "hurdle-nb1-normalizes"
]

VerificationTest[
  Module[{f = afHurdleFamily["Poisson", .2], mu = 1.7, p, expected},
    p = f["Parameters"]; expected = .8 mu/(1. - Exp[-mu]);
    Abs[afFamilyMean[f, mu, p] - expected] < 10^-12],
  True, TestID -> "hurdle-mean-accounts-for-zero-truncation"
]

VerificationTest[
  Module[{f = afZeroInflatedFamily["Poisson", .2], mu = 1.7},
    Abs[afFamilyMean[f, mu] - .8 mu] < 10^-12],
  True, TestID -> "zero-inflated-marginal-mean"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["Beta"]},
    f["SupportQ"][.5, 1] && !f["SupportQ"][0., 1] &&
      !f["SupportQ"][1., 1]],
  True, TestID -> "beta-open-unit-support"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["BetaBinomial"]},
    f["SupportQ"][3, 7] && !f["SupportQ"][8, 7] && !f["SupportQ"][2.5, 7]],
  True, TestID -> "beta-binomial-support"
]

VerificationTest[
  BlockRandom[SeedRandom[104729]; Module[{f = afResolveAdvancedFamily[
      <|"Family" -> "NegativeBinomial2", "Parameters" -> <|"Size" -> 4.|>|>],
      draws}, draws = Table[afFamilyRandomVariate[f, 2.5], {12000}];
    Abs[Mean[draws] - 2.5] < .09]],
  True, TestID -> "nb2-simulation-mean"
]

VerificationTest[
  BlockRandom[SeedRandom[104729]; Module[{f = afResolveAdvancedFamily[
      <|"Family" -> "Beta", "Parameters" -> <|"Precision" -> 9.|>|>], draws},
    draws = Table[afFamilyRandomVariate[f, .35], {12000}];
    Abs[Mean[draws] - .35] < .01]],
  True, TestID -> "beta-simulation-mean"
]

VerificationTest[
  FailureQ[afResolveAdvancedFamily["NotARealFamily"]],
  True, TestID -> "unknown-family-is-a-failure"
]

VerificationTest[
  FailureQ[afZeroInflatedFamily["Beta", .2]],
  True, TestID -> "zero-inflation-rejects-continuous-base-family"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial1"], mu = 2.4,
      p = <|"Dispersion" -> 10.^-12|>, y = 3},
    Abs[afFamilyLogDensity[f, y, mu, p] -
      Log[PDF[PoissonDistribution[mu], y]]] < 10^-9],
  True, TestID -> "nb1-poisson-limit-is-numerically-stable"
]

VerificationTest[
  Module[{f = afHurdleFamily["Poisson", .2], mu = 10.^-12, value},
    value = afFamilyLogDensity[f, 1, mu];
    afFiniteRealQ[value] && Abs[Exp[value] - .8] < 10^-10],
  True, TestID -> "hurdle-rare-event-normalizer-is-stable"
]

VerificationTest[
  Module[{f = afHurdleFamily["Poisson", .2], mu = 10.^-12, mean, variance},
    mean = afFamilyMean[f, mu]; variance = afFamilyVariance[f, mu];
    afFiniteRealQ[mean] && afFiniteRealQ[variance] &&
      Abs[mean - .8] < 10^-10 && Abs[variance - .16] < 10^-9],
  True, TestID -> "hurdle-rare-event-moments-are-stable"
]

VerificationTest[
  FailureQ[afZeroInflatedFamily["Poisson", "invalid"]] &&
    FailureQ[afHurdleFamily["NegativeBinomial2", 1.]],
  True, TestID -> "mixture-probability-validation-is-total"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial2"]},
    f["DispersionRole"] === "NegativeBinomialSize" &&
      f["DispersionParameter"] === "Size" &&
      TrueQ[f["VarianceIncludesDispersion"]] &&
      !TrueQ[f["SeparateScaleParameter"]]],
  True, TestID -> "advanced-dispersion-metadata-prevents-double-scaling"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial2"], mu = {2.}},
    Abs[First[geVarianceValues[f, mu, 4., {1}]] - 3.] < 10^-12],
  True, TestID -> "nb2-current-size-used-once-in-variance"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["Beta"], mu = {.25}},
    Abs[First[geVarianceValues[f, mu, 8., {1}]] - .25 .75/9.] < 10^-12],
  True, TestID -> "beta-precision-used-once-in-variance"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["BetaBinomial"], mu = {.3}, n = 10.,
      expected}, expected = .3 .7 (8. + n)/(n (8. + 1.));
    Abs[First[geVarianceValues[f, mu, 8., {n}]] - expected] < 10^-12],
  True, TestID -> "beta-binomial-variance-returned-on-proportion-scale"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial2"], p},
    p = gePIRLSWorkingData[Log[{2.}], {3.}, f, "Dispersion" -> 4.];
    AssociationQ[p] && afFiniteRealQ[First[p["WorkingWeights"]]] &&
      First[p["WorkingWeights"]] > 0.],
  True, TestID -> "advanced-pirls-uses-likelihood-curvature"
]

VerificationTest[
  Module[{f = afZeroInflatedFamily["Poisson", .25], mu = {2.}, eta = Log[{2.}], r},
    r = geResiduals[{0.}, mu, eta, f, "Response"];
    Abs[First[r] + 1.5] < 10^-12],
  True, TestID -> "zero-inflated-response-residual-uses-marginal-mean"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial2"], single, weighted},
    single = geLogDensity[f, 3., 2., 4., 1., 1];
    weighted = geLogDensity[f, 3., 2., 4., 2.5, 1];
    Abs[weighted - 2.5 single] < 10^-12],
  True, TestID -> "advanced-frequency-weight-applied-exactly-once"
]

VerificationTest[
  Module[{f = afResolveAdvancedFamily["NegativeBinomial2"]},
    FailureQ[geLogLikelihood[f, {1.}, {2.}, 4., {-1.}, {1}]] &&
      FailureQ[gePIRLSWorkingData[Log[{2.}], {1.}, f,
        Weights -> {-1.}, "Dispersion" -> 4.]]],
  True, TestID -> "negative-observation-weights-are-rejected"
]

End[];

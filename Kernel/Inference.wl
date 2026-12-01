(* ::Package:: *)

(*
  Private Gaussian-REML small-sample inference utilities.

  Scope and assumptions
  ---------------------
  * These routines implement contrast inference for Gaussian linear mixed
    models fitted by REML.  They do not fit a model and deliberately make no
    GLMM/nonlinear-model claim.
  * Phi is Cov[betaHat] at the REML estimate.  V is the marginal response
    covariance.  X is the full-rank fixed-effect design matrix.  Each element
    of vDerivatives is dV/dtheta_i, in the same local parameterization as the
    supplied variance-parameter covariance/information matrix.
  * The Kenward--Roger covariance calculation assumes V is locally a linear
    combination of known matrices (d^2 V/dtheta_i dtheta_j == 0), exactly the
    scope documented by pbkrtest::KRmodcomp.  A non-linear covariance
    parameterization must first be transformed to locally linear covariance
    parameters, or augmented with the omitted second-derivative terms.
  * Rank decisions use a relative eigensystem tolerance.  Singular information
    matrices are handled with a symmetric Moore--Penrose inverse.

  Algorithm provenance (independent Wolfram Language translation)
  ---------------------------------------------------------------
  Satterthwaite 1-df and multi-df formulas:
    reference-libraries/lmerTest/R/contest.R, functions contest1D and contestMD
    reference-libraries/lmerTest/R/lmer.R, function as_lmerModLT
    reference-libraries/lmerTest/pkg_notes/Satterthwaite_for_LMMs.Rmd
  Kenward--Roger covariance adjustment and moment matching:
    reference-libraries/pbkrtest/R/KR_vcovAdj.R, vcovAdj_internal
    reference-libraries/pbkrtest/R/KR_modcomp.R, .KR_adjust
    reference-libraries/pbkrtest/R/get_info_functions.R, Lb_ddf
  Primary statistical references:
    Satterthwaite, Biometrics Bulletin 2 (1946), 110--114.
    Kenward and Roger, Biometrics 53 (1997), 983--997.
    Halekoh and Hojsgard, Journal of Statistical Software 59(9) (2014), 1--32,
      https://doi.org/10.18637/jss.v059.i09

  No symbol in this file is exported from MMAMixedEffects`.
*)

(* Every definition below names its symbol with an explicit context.  The
   Begin/End pair makes pattern and Module variables private as well; without
   it they were created in whatever context loaded the file. *)
Begin["MMAMixedEffects`Private`"];

ClearAll[
  MMAMixedEffects`Private`inferenceSymmetrize,
  MMAMixedEffects`Private`inferencePseudoInverse,
  MMAMixedEffects`Private`inferenceRank,
  MMAMixedEffects`Private`inferenceQuadraticForm,
  MMAMixedEffects`Private`inferenceSurvivalT,
  MMAMixedEffects`Private`inferenceSurvivalF,
  MMAMixedEffects`Private`inferenceTQuantile,
  MMAMixedEffects`Private`inferenceConfidenceIntervals,
  MMAMixedEffects`Private`varianceParameterCovariance,
  MMAMixedEffects`Private`fixedEffectCovarianceDerivatives,
  MMAMixedEffects`Private`remlExpectedInformation,
  MMAMixedEffects`Private`satterthwaiteDenominatorDF,
  MMAMixedEffects`Private`satterthwaiteFDenominatorDF,
  MMAMixedEffects`Private`satterthwaiteInference,
  MMAMixedEffects`Private`satterthwaiteInferenceFromV,
  MMAMixedEffects`Private`kenwardRogerCovarianceAdjustment,
  MMAMixedEffects`Private`kenwardRogerMoments,
  MMAMixedEffects`Private`kenwardRogerInference,
  MMAMixedEffects`Private`kenwardRoger1DInference,
  MMAMixedEffects`Private`centralDifferenceStep,
  MMAMixedEffects`Private`centralDifferenceJacobian,
  MMAMixedEffects`Private`centralDifferenceHessian,
  MMAMixedEffects`Private`centralDifferenceDerivativeCheck
];

MMAMixedEffects`Private`inferenceSymmetrize[m_?MatrixQ] := N[(m + Transpose[m])/2];

MMAMixedEffects`Private`inferencePseudoInverse[m_?MatrixQ, tolerance_: 10.^-10] :=
 Module[{s, vals, vecs, cutoff, keep},
  s = MMAMixedEffects`Private`inferenceSymmetrize[m];
  {vals, vecs} = Eigensystem[s];
  cutoff = tolerance Max[1., Max[Abs[vals]]];
  keep = UnitStep[Abs[vals] - cutoff];
  MMAMixedEffects`Private`inferenceSymmetrize[
    Transpose[vecs].DiagonalMatrix[MapThread[If[#2 == 0, 0., 1./#1] &, {vals, keep}]].vecs]
];

MMAMixedEffects`Private`inferenceRank[m_?MatrixQ, tolerance_: 10.^-10] :=
 Module[{vals = Eigenvalues[MMAMixedEffects`Private`inferenceSymmetrize[m]], cutoff},
  cutoff = tolerance Max[1., Max[Abs[vals]]];
  Count[vals, x_ /; x > cutoff]
];

MMAMixedEffects`Private`inferenceQuadraticForm[x_?VectorQ, a_?MatrixQ] :=
  N[x.a.x];

MMAMixedEffects`Private`inferenceSurvivalT[x_, df_] := Which[
  df === Infinity || (NumericQ[df] && df > 10.^12),
    1. - CDF[NormalDistribution[], x],
  NumericQ[df] && df > 0., 1. - CDF[StudentTDistribution[df], x],
  True, Indeterminate
];

MMAMixedEffects`Private`inferenceSurvivalF[x_, ndf_, ddf_] := Which[
  !(NumericQ[x] && NumericQ[ndf] && ndf > 0.), Indeterminate,
  ddf === Infinity || (NumericQ[ddf] && ddf > 10.^12),
    1. - CDF[ChiSquareDistribution[ndf], ndf x],
  NumericQ[ddf] && ddf > 0., 1. - CDF[FRatioDistribution[ndf, ddf], x],
  True, Indeterminate
];

MMAMixedEffects`Private`inferenceTQuantile[level_, df_] := Module[{p = (1. + level)/2.},
  If[df === Infinity || (NumericQ[df] && df > 10.^12),
    InverseCDF[NormalDistribution[], p],
    InverseCDF[StudentTDistribution[df], p]]
];

MMAMixedEffects`Private`inferenceConfidenceIntervals[estimate_, se_, df_, level_] :=
 Module[{crit = MMAMixedEffects`Private`inferenceTQuantile[level, df]},
  If[ListQ[estimate],
    MapThread[{#1 - crit #2, #1 + crit #2} &, {estimate, se}],
    {estimate - crit se, estimate + crit se}]
];

(* Accept either Cov(thetaHat), observed/expected information for thetaHat, or
   Automatic.  Hessian means the Hessian of -2 log likelihood/deviance, hence
   the lmerTest convention Cov(thetaHat) = 2 Hessian^+ is used. *)
MMAMixedEffects`Private`varianceParameterCovariance[spec_, tolerance_: 10.^-10] := Which[
  MatrixQ[spec], MMAMixedEffects`Private`inferenceSymmetrize[spec],
  AssociationQ[spec] && KeyExistsQ[spec, "Covariance"],
    MMAMixedEffects`Private`inferenceSymmetrize[spec["Covariance"]],
  AssociationQ[spec] && KeyExistsQ[spec, "Information"],
    MMAMixedEffects`Private`inferencePseudoInverse[spec["Information"], tolerance],
  AssociationQ[spec] && KeyExistsQ[spec, "DevianceHessian"],
    2. MMAMixedEffects`Private`inferencePseudoInverse[spec["DevianceHessian"], tolerance],
  True, $Failed
];

(* d Phi/dtheta_i = Phi X' V^-1 (dV/dtheta_i) V^-1 X Phi. *)
MMAMixedEffects`Private`fixedEffectCovarianceDerivatives[
    phi_?MatrixQ, v_?MatrixQ, vDerivatives_List, x_?MatrixQ,
    tolerance_: 10.^-10] := Module[{vinv, a},
  vinv = MMAMixedEffects`Private`inferencePseudoInverse[v, tolerance];
  a = vinv.x.phi;
  Map[MMAMixedEffects`Private`inferenceSymmetrize[Transpose[a].#.a] &, vDerivatives]
];

(* Expected REML information I_ij = Tr[P G_i P G_j]/2, with
   P = V^-1 - V^-1 X Phi X' V^-1. *)
MMAMixedEffects`Private`remlExpectedInformation[
    phi_?MatrixQ, v_?MatrixQ, vDerivatives_List, x_?MatrixQ,
    tolerance_: 10.^-10] := Module[{vinv, p, k},
  vinv = MMAMixedEffects`Private`inferencePseudoInverse[v, tolerance];
  p = MMAMixedEffects`Private`inferenceSymmetrize[
    vinv - vinv.x.phi.Transpose[x].vinv];
  k = Length[vDerivatives];
  Table[0.5 Tr[p.vDerivatives[[i]].p.vDerivatives[[j]]], {i, k}, {j, k}]
];

(* lmerTest::contest1D: nu = 2 var(L beta)^2/(g' Cov(theta) g). *)
MMAMixedEffects`Private`satterthwaiteDenominatorDF[
    variance_?NumericQ, gradient_?VectorQ, varParCov_?MatrixQ,
    tolerance_: 10.^-12] := Module[{den, scale},
  den = MMAMixedEffects`Private`inferenceQuadraticForm[gradient, varParCov];
  scale = tolerance Max[1., variance^2];
  Which[den < -scale, Indeterminate, den <= scale, Infinity,
    True, N[2. variance^2/den]]
];

(* lmerTest::get_Fstat_ddf: match equal component dfs by their mean; otherwise
   moment-match the sum of independent squared t statistics. *)
MMAMixedEffects`Private`satterthwaiteFDenominatorDF[nu_List, tolerance_: 10.^-8] := Which[
  Length[nu] == 0, Indeterminate,
  Length[nu] == 1, First[nu],
  MemberQ[nu, Indeterminate], Indeterminate,
  AllTrue[nu, # === Infinity &], Infinity,
  Max[Abs[Differences[nu]]] < tolerance, Mean[nu],
  AnyTrue[nu, NumericQ[#] && # <= 2. &], 2.,
  True, Module[{e = Total[Map[If[# === Infinity, 1., #/(# - 2.)] &, nu]]},
    If[Abs[e - Length[nu]] < tolerance, Infinity, 2. e/(e - Length[nu])]]
];

Options[MMAMixedEffects`Private`satterthwaiteInference] = {
  "RightHandSide" -> 0., ConfidenceLevel -> 0.95, "RankTolerance" -> 10.^-10
};

MMAMixedEffects`Private`satterthwaiteInference[
    beta_?VectorQ, phi_?MatrixQ, varParSpec_, phiDerivatives_List,
    contrast_, OptionsPattern[]] := Module[
  {l, rhs, level, tol, varParCov, estimate, c, se, vals, vecs, order, cutoff,
   keep, q, rows, componentGradients, componentDF, ddf, delta, f, p, ci,
   variance, gradient, t},
  l = If[VectorQ[contrast], {contrast}, contrast];
  rhs = OptionValue["RightHandSide"];
  rhs = If[ListQ[rhs], N[rhs], ConstantArray[N[rhs], Length[l]]];
  level = OptionValue[ConfidenceLevel]; tol = OptionValue["RankTolerance"];
  varParCov = MMAMixedEffects`Private`varianceParameterCovariance[varParSpec, tol];
  If[varParCov === $Failed || Dimensions[l][[2]] =!= Length[beta] ||
     Length[rhs] =!= Length[l], Return[$Failed]];
  estimate = N[l.beta];
  c = MMAMixedEffects`Private`inferenceSymmetrize[l.phi.Transpose[l]];
  se = Sqrt[Clip[Diagonal[c], {0., Infinity}]];
  If[Length[l] == 1,
    variance = First[c][[1]];
    gradient = Map[First[l].#.First[l] &, phiDerivatives];
    ddf = MMAMixedEffects`Private`satterthwaiteDenominatorDF[
      variance, gradient, varParCov];
    t = (First[estimate] - First[rhs])/First[se];
    p = 2. MMAMixedEffects`Private`inferenceSurvivalT[Abs[t], ddf];
    ci = MMAMixedEffects`Private`inferenceConfidenceIntervals[
      First[estimate], First[se], ddf, level];
    Return[<|"Method" -> "Satterthwaite", "Estimate" -> First[estimate],
      "StandardError" -> First[se], "NumeratorDegreesOfFreedom" -> 1,
      "DenominatorDegreesOfFreedom" -> ddf, "Statistic" -> t,
      "StatisticType" -> "t", "PValue" -> p, "ConfidenceInterval" -> ci,
      "ConfidenceLevel" -> level, "FScaling" -> 1., "ContrastRank" -> 1,
      "ComponentDegreesOfFreedom" -> {ddf}|>]
  ];
  {vals, vecs} = Eigensystem[c];
  order = Reverse[Ordering[vals]]; vals = vals[[order]]; vecs = vecs[[order]];
  cutoff = tol Max[1., Max[Abs[vals]]]; keep = Flatten[Position[vals, x_ /; x > cutoff]];
  q = Length[keep];
  If[q == 0, Return[$Failed]];
  vals = vals[[keep]]; rows = vecs[[keep]].l;
  componentGradients = Table[Map[rows[[m]].#.rows[[m]] &, phiDerivatives], {m, q}];
  componentDF = Table[MMAMixedEffects`Private`satterthwaiteDenominatorDF[
    vals[[m]], componentGradients[[m]], varParCov], {m, q}];
  ddf = MMAMixedEffects`Private`satterthwaiteFDenominatorDF[componentDF];
  delta = estimate - rhs;
  f = N[delta.MMAMixedEffects`Private`inferencePseudoInverse[c, tol].delta/q];
  p = MMAMixedEffects`Private`inferenceSurvivalF[f, q, ddf];
  ci = MMAMixedEffects`Private`inferenceConfidenceIntervals[estimate, se, ddf, level];
  <|"Method" -> "Satterthwaite", "Estimate" -> estimate,
    "StandardError" -> se, "NumeratorDegreesOfFreedom" -> q,
    "DenominatorDegreesOfFreedom" -> ddf, "Statistic" -> f,
    "StatisticType" -> "F", "PValue" -> p, "ConfidenceInterval" -> ci,
    "ConfidenceIntervalType" -> "Marginal", "ConfidenceLevel" -> level,
    "FScaling" -> 1., "ContrastRank" -> q,
    "ComponentDegreesOfFreedom" -> componentDF|>
];

Options[MMAMixedEffects`Private`satterthwaiteInferenceFromV] =
  Options[MMAMixedEffects`Private`satterthwaiteInference];

(* Convenience route when the caller naturally has derivatives of V rather
   than derivatives of Phi.  Keeping this transformation explicit makes it
   possible to validate analytic V derivatives independently. *)
MMAMixedEffects`Private`satterthwaiteInferenceFromV[
    beta_?VectorQ, phi_?MatrixQ, v_?MatrixQ, vDerivatives_List, x_?MatrixQ,
    varParSpec_, contrast_, OptionsPattern[]] :=
  MMAMixedEffects`Private`satterthwaiteInference[beta, phi, varParSpec,
    MMAMixedEffects`Private`fixedEffectCovarianceDerivatives[phi, v,
      vDerivatives, x, OptionValue["RankTolerance"]], contrast,
    "RightHandSide" -> OptionValue["RightHandSide"],
    ConfidenceLevel -> OptionValue[ConfidenceLevel],
    "RankTolerance" -> OptionValue["RankTolerance"]];

(* Direct translation of pbkrtest::vcovAdj_internal.  If varianceSpec is
   Automatic, pbkrtest's internal W = 2 IE2^+ is used.  A supplied covariance
   or information matrix must use the same local theta coordinates as G_i. *)
MMAMixedEffects`Private`kenwardRogerCovarianceAdjustment[
    phi_?MatrixQ, v_?MatrixQ, vDerivatives_List, x_?MatrixQ,
    varianceSpec_: Automatic, tolerance_: 10.^-10] := Module[
  {vinv, tt, hh, oo, pList, k, q, ktrace, ie2, w, u, phiA, cov},
  vinv = MMAMixedEffects`Private`inferencePseudoInverse[v, tolerance];
  tt = vinv.x; k = Length[vDerivatives];
  hh = Map[#.vinv &, vDerivatives]; oo = Map[#.x &, hh];
  pList = Map[MMAMixedEffects`Private`inferenceSymmetrize[-Transpose[#].tt] &, oo];
  q[i_, j_] := Transpose[oo[[i]]].vinv.oo[[j]];
  ktrace = Table[Total[Flatten[Transpose[hh[[i]]] hh[[j]]]], {i, k}, {j, k}];
  ie2 = Table[ktrace[[i, j]] - 2. Total[Flatten[phi q[i, j]]] +
      Total[Flatten[(phi.pList[[i]]) (pList[[j]].phi)]], {i, k}, {j, k}];
  ie2 = MMAMixedEffects`Private`inferenceSymmetrize[ie2];
  w = If[varianceSpec === Automatic,
    2. MMAMixedEffects`Private`inferencePseudoInverse[ie2, tolerance],
    cov = MMAMixedEffects`Private`varianceParameterCovariance[varianceSpec, tolerance];
    If[cov === $Failed, Return[$Failed], cov]];
  u = Sum[w[[i, j]] (q[i, j] - pList[[i]].phi.pList[[j]]),
    {i, k}, {j, k}];
  u = MMAMixedEffects`Private`inferenceSymmetrize[u];
  phiA = MMAMixedEffects`Private`inferenceSymmetrize[phi + 2. phi.u.phi];
  <|"AdjustedCovariance" -> phiA, "UnadjustedCovariance" -> N[phi],
    "PDerivativeMatrices" -> pList, "VarianceParameterCovariance" -> w,
    "InformationMatrix" -> ie2, "CorrectionMatrix" -> u,
    "InformationRank" -> MMAMixedEffects`Private`inferenceRank[ie2, tolerance]|>
];

(* Direct translation of pbkrtest::.KR_adjust moment equations. *)
MMAMixedEffects`Private`kenwardRogerMoments[
    phi_?MatrixQ, pList_List, w_?MatrixQ, contrast_, tolerance_: 10.^-10] := Module[
  {l, c, theta, thetaPhi, k, a1 = 0., a2 = 0., ui, uj, e, q, b, g,
   den, c1, c2, c3, v0, v1, v2, rho, ddf, scale},
  l = If[VectorQ[contrast], {contrast}, contrast];
  c = MMAMixedEffects`Private`inferenceSymmetrize[l.phi.Transpose[l]];
  q = MMAMixedEffects`Private`inferenceRank[c, tolerance];
  If[q == 0, Return[$Failed]];
  theta = Transpose[l].MMAMixedEffects`Private`inferencePseudoInverse[c, tolerance].l;
  thetaPhi = theta.phi; k = Length[pList];
  Do[e = If[i == j, 1., 2.];
    ui = thetaPhi.pList[[i]].phi; uj = thetaPhi.pList[[j]].phi;
    a1 += e w[[i, j]] Tr[ui] Tr[uj];
    a2 += e w[[i, j]] Total[Flatten[ui Transpose[uj]]],
    {i, k}, {j, i, k}];
  b = (a1 + 6. a2)/(2. q);
  If[Abs[a2] <= tolerance,
    Return[<|"A1" -> a1, "A2" -> a2, "B" -> b, "Rho" -> 0.,
      "DenominatorDegreesOfFreedom" -> Infinity, "FScaling" -> 1.|>]];
  g = ((q + 1.) a1 - (q + 4.) a2)/((q + 2.) a2);
  den = 3. q + 2. (1. - g);
  c1 = g/den; c2 = (q - g)/den; c3 = (q + 2. - g)/den;
  v0 = 1. + c1 b; v1 = 1. - c2 b; v2 = 1. - c3 b;
  If[Abs[v0] < tolerance, v0 = 0.];
  If[Abs[v1] < tolerance || Abs[v2] < tolerance, Return[$Failed]];
  rho = ((1. - a2/q)/v1)^2 v0/(q v2);
  If[Abs[q rho - 1.] < tolerance,
    ddf = Infinity, ddf = 4. + (q + 2.)/(q rho - 1.)];
  scale = If[ddf === Infinity, 1. - a2/q,
    If[Abs[ddf - 2.] < 0.01, 1., ddf (1. - a2/q)/(ddf - 2.)]];
  <|"A1" -> a1, "A2" -> a2, "B" -> b, "Rho" -> rho,
    "DenominatorDegreesOfFreedom" -> ddf, "FScaling" -> scale|>
];

Options[MMAMixedEffects`Private`kenwardRogerInference] = {
  "RightHandSide" -> 0., ConfidenceLevel -> 0.95, "RankTolerance" -> 10.^-10
};
Options[MMAMixedEffects`Private`kenwardRoger1DInference] =
  Options[MMAMixedEffects`Private`kenwardRogerInference];

MMAMixedEffects`Private`kenwardRogerInference[
    beta_?VectorQ, phi_?MatrixQ, v_?MatrixQ, vDerivatives_List, x_?MatrixQ,
    contrast_, varianceSpec_, OptionsPattern[]] := Module[
  {l, rhs, level, tol, adj, moments, phiA, estimate, delta, cAdj, se, q,
   f0, f, ddf, scale, p, ci},
  l = If[VectorQ[contrast], {contrast}, contrast];
  rhs = OptionValue["RightHandSide"];
  rhs = If[ListQ[rhs], N[rhs], ConstantArray[N[rhs], Length[l]]];
  level = OptionValue[ConfidenceLevel]; tol = OptionValue["RankTolerance"];
  If[Dimensions[l][[2]] =!= Length[beta] || Length[rhs] =!= Length[l], Return[$Failed]];
  adj = MMAMixedEffects`Private`kenwardRogerCovarianceAdjustment[
    phi, v, vDerivatives, x, varianceSpec, tol];
  If[adj === $Failed, Return[$Failed]];
  moments = MMAMixedEffects`Private`kenwardRogerMoments[phi,
    adj["PDerivativeMatrices"], adj["VarianceParameterCovariance"], l, tol];
  If[moments === $Failed, Return[$Failed]];
  phiA = adj["AdjustedCovariance"]; estimate = N[l.beta]; delta = estimate - rhs;
  cAdj = MMAMixedEffects`Private`inferenceSymmetrize[l.phiA.Transpose[l]];
  se = Sqrt[Clip[Diagonal[cAdj], {0., Infinity}]];
  q = MMAMixedEffects`Private`inferenceRank[l.phi.Transpose[l], tol];
  f0 = N[delta.MMAMixedEffects`Private`inferencePseudoInverse[cAdj, tol].delta/q];
  ddf = moments["DenominatorDegreesOfFreedom"]; scale = moments["FScaling"];
  f = scale f0; p = MMAMixedEffects`Private`inferenceSurvivalF[f, q, ddf];
  ci = MMAMixedEffects`Private`inferenceConfidenceIntervals[estimate, se, ddf, level];
  <|"Method" -> "KenwardRoger", "Estimate" -> If[q == 1, First[estimate], estimate],
    "StandardError" -> If[q == 1, First[se], se],
    "NumeratorDegreesOfFreedom" -> q, "DenominatorDegreesOfFreedom" -> ddf,
    "Statistic" -> f, "UnscaledStatistic" -> f0, "StatisticType" -> "F",
    "PValue" -> p, "ConfidenceInterval" -> If[q == 1, First[ci], ci],
    "ConfidenceIntervalType" -> If[q == 1, "Wald", "Marginal"],
    "ConfidenceLevel" -> level, "FScaling" -> scale, "ContrastRank" -> q,
    "AdjustedCovariance" -> phiA, "AdjustmentDiagnostics" -> moments|>
];

(* lmerTest's 1-df KR presentation: adjusted SE plus pbkrtest::Lb_ddf and a
   two-sided t test.  FScaling remains 1 because no KR F moment scaling is used. *)
MMAMixedEffects`Private`kenwardRoger1DInference[
    beta_?VectorQ, phi_?MatrixQ, v_?MatrixQ, vDerivatives_List, x_?MatrixQ,
    contrast_?VectorQ, varianceSpec_, OptionsPattern[]] := Module[
  {base, estimate, se, rhs, ddf, t, p, level, ci},
  base = MMAMixedEffects`Private`kenwardRogerInference[beta, phi, v,
    vDerivatives, x, contrast, varianceSpec,
    "RightHandSide" -> OptionValue["RightHandSide"],
    ConfidenceLevel -> OptionValue[ConfidenceLevel],
    "RankTolerance" -> OptionValue["RankTolerance"]];
  If[base === $Failed, Return[$Failed]];
  estimate = base["Estimate"]; se = base["StandardError"];
  rhs = OptionValue["RightHandSide"]; ddf = base["DenominatorDegreesOfFreedom"];
  level = OptionValue[ConfidenceLevel]; t = (estimate - rhs)/se;
  p = 2. MMAMixedEffects`Private`inferenceSurvivalT[Abs[t], ddf];
  ci = MMAMixedEffects`Private`inferenceConfidenceIntervals[estimate, se, ddf, level];
  Join[base, <|"Statistic" -> t, "UnscaledStatistic" -> t,
    "StatisticType" -> "t", "PValue" -> p, "ConfidenceInterval" -> ci,
    "ConfidenceIntervalType" -> "Wald", "FScaling" -> 1.|>]
];

MMAMixedEffects`Private`centralDifferenceStep[x_?VectorQ, step_] := Which[
  VectorQ[step, NumericQ] && Length[step] == Length[x], N[step],
  NumericQ[step], ConstantArray[N[step], Length[x]],
  True, ($MachineEpsilon^(1/3)) Map[Max[1., Abs[N[#]]] &, x]
];

(* Returns one derivative with the same dimensions as f[x] for each x_i. *)
MMAMixedEffects`Private`centralDifferenceJacobian[f_, x_?VectorQ, step_: Automatic] :=
 Module[{h = MMAMixedEffects`Private`centralDifferenceStep[x, step], e},
  Table[e = UnitVector[Length[x], i]; N[(f[x + h[[i]] e] - f[x - h[[i]] e])/(2. h[[i]])],
    {i, Length[x]}]
];

MMAMixedEffects`Private`centralDifferenceHessian[f_, x_?VectorQ, step_: Automatic] :=
 Module[{h = MMAMixedEffects`Private`centralDifferenceStep[x, step], n = Length[x], e, f0},
  e[i_] := UnitVector[n, i]; f0 = f[x];
  Table[If[i == j,
    N[(f[x + h[[i]] e[i]] - 2. f0 + f[x - h[[i]] e[i]])/h[[i]]^2],
    N[(f[x + h[[i]] e[i] + h[[j]] e[j]] -
       f[x + h[[i]] e[i] - h[[j]] e[j]] -
       f[x - h[[i]] e[i] + h[[j]] e[j]] +
       f[x - h[[i]] e[i] - h[[j]] e[j]])/(4. h[[i]] h[[j]])]],
   {i, n}, {j, n}]
];

MMAMixedEffects`Private`centralDifferenceDerivativeCheck[
    analytic_List, numeric_List, absoluteTolerance_: 10.^-6,
    relativeTolerance_: 10.^-5] := Module[{abs, scale, rel},
  If[Dimensions[analytic] =!= Dimensions[numeric],
    Return[<|"Passed" -> False, "Reason" -> "DimensionMismatch"|>]];
  abs = Max[Abs[Flatten[N[analytic - numeric]]]];
  scale = Max[1., Max[Abs[Flatten[N[analytic]]]], Max[Abs[Flatten[N[numeric]]]]];
  rel = abs/scale;
  <|"Passed" -> TrueQ[abs <= absoluteTolerance || rel <= relativeTolerance],
    "MaximumAbsoluteError" -> abs, "MaximumRelativeError" -> rel,
    "AbsoluteTolerance" -> absoluteTolerance,
    "RelativeTolerance" -> relativeTolerance|>
];

End[];

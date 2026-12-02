(* Examples for the MMAMixedEffects reference pages.

   Every expression below is held, evaluated in order by
   BuildDocumentation.wls, and written to the page together with the output
   it actually produced.  Nothing on a reference page is typed in by hand.

   An example is {caption, input} or {caption, {input1, input2, ...}},
   optionally followed by expectations for its last input:
     "Message"  the input must issue a message (shown on the page)
     "Failure"  the input returns $Failed or a Failure object on purpose
   An input ending in a semicolon is shown without output.  All data sets are
   generated deterministically, so the pages do not depend on external files. *)

Module[{needs, defNormal, defData, defSerial, defSpread, defNested, defCrossed,
  defBoundary, defBinary, defTrial, defCount, defPositive, defOver, defZero,
  defGaussian, defGrowth, defFit},

needs = HoldComplete[Needs["MMAMixedEffects`"]];

defNormal = HoldComplete[pseudoNormal[k_Integer] := InverseCDF[NormalDistribution[],
   .001 + .998 FractionalPart[997. Abs[Sin[12.9898 k]]]]];

defData = HoldComplete[data = Flatten[Table[{N[t], "S" <> IntegerString[i, 10, 2],
     250. + 10. t + 25. Sin[1.7 i] + 4. Cos[2.3 i] t +
      6. Sin[3.1 i + 2.7 t + .5 t^2]}, {i, 12}, {t, 0, 7}], 1];];

defFit = HoldComplete[fit = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
    {time, subject}];];

defSerial = HoldComplete[serialData = Flatten[Table[Module[{noise = 0.},
      Table[noise = .6 noise + pseudoNormal[100 i + t];
       {N[t], "S" <> IntegerString[i, 10, 2], 20. + 1.5 t + 3. Sin[1.9 i] + noise},
       {t, 1, 10}]], {i, 12}], 1];];

defSpread = HoldComplete[spreadData = Flatten[Table[{N[t], "S" <> IntegerString[i, 10, 2],
     5. + 2. t + 2. Sin[1.9 i] + .3 (t + 1.)^.8 pseudoNormal[1000 + 100 i + t]},
    {i, 16}, {t, 0, 7}], 1];];

defNested = HoldComplete[nestedData = Flatten[Table[{N[t], s, p,
     5. + .7 t + 1.5 Sin[2. s] + .8 Cos[1.7 s + 2.9 p] +
      .4 Sin[2.1 s + 1.3 p + 1.9 t]}, {s, 4}, {p, 3}, {t, 0, 3}], 2];];

defCrossed = HoldComplete[crossedData = Flatten[Table[{Mod[s + k, 2], "subject " <> ToString[s],
     "item " <> ToString[k], 3. + .5 Mod[s + k, 2] + .9 Sin[1.9 s] + .6 Cos[2.6 k] +
      .35 Sin[1.3 s + 2.2 k + .7 s k]}, {s, 8}, {k, 6}], 1];];

defBoundary = HoldComplete[boundaryData = Flatten[Table[{N[t], "S" <> IntegerString[i, 10, 2],
     5. + 2. t + 3. Sin[1.9 i] + .5 pseudoNormal[40 i + t]}, {i, 10}, {t, 0, 5}], 1];];

defBinary = HoldComplete[binaryData = Flatten[Table[
     With[{p = 1/(1 + Exp[-(-1.2 + .5 t + 1.1 Sin[2.4 g])])},
      {N[t], "G" <> IntegerString[g, 10, 2],
       Boole[FractionalPart[997. Abs[Sin[12.9898 g + 78.233 t]]] < p]}],
     {g, 14}, {t, 0, 5}], 1];];

defTrial = HoldComplete[trialData = Flatten[Table[With[{size = 8 + Mod[3 h + p, 9]},
      {N[p], "herd " <> ToString[h], size, Min[size,
        Floor[size/(1 + Exp[-(-1. - .4 p + .7 Sin[2.1 h])]) +
          FractionalPart[997. Abs[Sin[12.9898 (50 h + p)]]]]]}], {h, 12}, {p, 1, 4}], 1];];

defCount = HoldComplete[countData = Flatten[Table[
     With[{e = 1. + Mod[3 g + k, 4], d = N[Mod[k, 3]]},
      {d, "site " <> ToString[g], e, Floor[e Exp[.3 + .35 d + .5 Sin[2.2 g]] +
         FractionalPart[997. Abs[Sin[3.7 g + 9.1 k]]]]}], {g, 10}, {k, 8}], 1];];

defPositive = HoldComplete[positiveData = Flatten[Table[With[{x = N[Mod[k, 4]]},
      {x, "batch " <> ToString[g],
       Exp[.5 + .3 x + .4 Sin[1.7 g] + .25 pseudoNormal[300 g + k]]}], {g, 10}, {k, 8}], 1];];

defOver = HoldComplete[overData = Flatten[Table[With[{d = N[Mod[k, 3]]},
      {d, "site " <> ToString[g], Floor[Exp[1. + .35 d + .4 Sin[2.2 g] +
           .7 pseudoNormal[500 g + k]] + FractionalPart[997. Abs[Sin[12.9898 (7 g + 3 k)]]]]}],
     {g, 8}, {k, 6}], 1];];

defZero = HoldComplete[zeroData = MapIndexed[
    If[Mod[First[#2], 4] == 0, ReplacePart[#1, 3 -> 0], #1] &, overData];];

defGaussian = HoldComplete[gaussianData = Flatten[Table[{N[t], "S" <> ToString[i],
     2. + .5 t + Sin[1.7 i] + .3 Sin[3.1 i + 2.7 t]}, {i, 8}, {t, 0, 4}], 1];];

defGrowth = HoldComplete[growthData = Flatten[Table[{N[t], "S" <> IntegerString[i, 10, 2],
     (100. + 12. Sin[1.9 i]) (1 - Exp[-.4 Exp[.15 Cos[2.7 i]] t]) +
      2. pseudoNormal[700 i + t]}, {i, 10}, {t, 1, 8}], 1];];

<|

(* ================================================================== *)
"MixedEffectsModelFit" -> <|
"Initialization" -> {needs, defNormal, defData, defSerial, defSpread, defNested,
  defCrossed, defBoundary},
"AuditFit" -> HoldComplete[fit],
"Basic" -> {
 {"Create repeated measurements of 12 subjects at 8 times. Each row is {time, subject, response}:",
  {defData, HoldComplete[Take[data, 3]]}},
 {"Fit a population line with a correlated random intercept and slope for every subject:",
  HoldComplete[fit = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
     {time, subject}]]},
 {"The fixed effects, the covariance matrix of the random effects, and the residual variance:",
  HoldComplete[fit[{"FixedEffects", "RandomEffectCovariances", "ResidualVariance"}]]},
 {"Predict the response of a subject in the data and of a subject that was not observed:",
  HoldComplete[{fit[3.5, "S04"], fit[3.5, "a new subject"]}]},
 {"Compare the subject-specific fitted lines with the data of three subjects:",
  HoldComplete[Show[ListPlot[Table[Cases[data, {t_, s, y_} :> {t, y}],
      {s, {"S01", "S03", "S04"}}]],
    Plot[{fit[t, "S01"], fit[t, "S03"], fit[t, "S04"]}, {t, 0, 7}],
    AxesLabel -> {"time", "response"}]]}},
"Sections" -> {
{"Scope", {
 {"Use maximum likelihood instead of restricted maximum likelihood:",
  HoldComplete[mlFit = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
      {time, subject}, Method -> "ML"];
    mlFit[{"Method", "LogLikelihood", "ResidualVariance"}]]},
 {"Fixed-effect terms are ordinary numeric expressions of the variables:",
  HoldComplete[MixedEffectsModelFit[data, {1, time, Sin[time]}, {{1}, subject},
     {time, subject}]["FixedEffects"]]},
 {"Give the intercept and the slope separate specifications to make them uncorrelated:",
  HoldComplete[independentFit = MixedEffectsModelFit[data, {1, time},
      {{{1}, subject}, {{time}, subject}}, {time, subject}];
    independentFit["RandomEffectCovariances"]]},
 {"Cross two grouping factors. Every one of 8 subjects responds to every one of 6 items; each row is {condition, subject, item, response}:",
  {defCrossed,
   HoldComplete[crossedFit = MixedEffectsModelFit[crossedData, {1, condition},
       {{{1}, subject}, {{1}, item}}, {condition, subject, item}];
     crossedFit[{"FixedEffects", "RandomEffectStandardDeviations"}]]}},
 {"Nest subjects within sites. Subjects are numbered 1 to 3 at each of 4 sites; each row is {time, site, subject, response}:",
  {defNested,
   HoldComplete[nestedFit = MixedEffectsModelFit[nestedData, {1, time},
       {{{1}, site}, {{1}, NestedGrouping[site, subject]}}, {time, site, subject}];
     nestedFit["RandomEffectStandardDeviations"]]}}}},
{"Generalizations & Extensions", {
 {"Simulate 12 series with first-order autoregressive noise of coefficient 0.6 and estimate the coefficient together with the variance components:",
  {defNormal, defSerial,
   HoldComplete[ar1Fit = MixedEffectsModelFit[serialData, {1, time}, {{1}, subject},
       {time, subject}, ResidualCorrelation -> {"AR1", Automatic},
       ResidualGrouping -> subject, ResidualCovariate -> time];
     ar1Fit["ResidualParameterEstimates"]]}},
 {"Hold the coefficient at a given value instead of estimating it:",
  HoldComplete[fixedFit = MixedEffectsModelFit[serialData, {1, time}, {{1}, subject},
      {time, subject}, ResidualCorrelation -> <|"Type" -> "AR1", "Phi" -> .5|>,
      ResidualGrouping -> subject, ResidualCovariate -> time];
    {fixedFit["LogLikelihood"], ar1Fit["LogLikelihood"]}]},
 {"Let the residual standard deviation grow as a power of a covariate and estimate the power:",
  {defSpread,
   HoldComplete[powerFit = MixedEffectsModelFit[spreadData, {1, time}, {{1}, subject},
       {time, subject}, VarianceFunction -> {"Power", Automatic},
       VarianceCovariate -> time + 1];
     powerFit["ResidualParameterEstimates"]]}},
 {"Estimate the ratio of the residual standard deviations of two strata:",
  HoldComplete[MixedEffectsModelFit[data, {1, time}, {{1}, subject}, {time, subject},
     VarianceFunction -> <|"Type" -> "ByLevel", "Ratios" -> Automatic|>,
     VarianceStrata -> Boole[time > 3]]["ResidualParameterEstimates"]]}}},
{"Options", {
 {"With the default DegreesOfFreedomMethod, fixed effects are referred to a normal distribution:",
  HoldComplete[KeyTake[#, {"Parameter", "Statistic", "StatisticType", "PValue"}] & /@
    fit["ParameterTableEntries"]]},
 {"Kenward-Roger inference gives finite denominator degrees of freedom:",
  HoldComplete[krFit = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
      {time, subject}, DegreesOfFreedomMethod -> "KenwardRoger"];
    KeyTake[#, {"Parameter", "Statistic", "StatisticType", "DenominatorDegreesOfFreedom",
       "PValue"}] & /@ krFit["ParameterTableEntries"]]},
 {"An offset is a term whose coefficient is fixed at one. Moving 10 time into LinearOffsetFunction lowers the fitted slope by exactly 10:",
  HoldComplete[{MixedEffectsModelFit[data, {1, time}, {{1}, subject},
       {time, subject}]["FixedEffects"],
    MixedEffectsModelFit[data, {1, time}, {{1}, subject}, {time, subject},
       LinearOffsetFunction -> 10 time]["FixedEffects"]}]},
 {"Weights are inverse residual-variance weights and can be an expression of the variables:",
  HoldComplete[MixedEffectsModelFit[data, {1, time}, {{1}, subject}, {time, subject},
     Weights -> 1/(1 + time)]["FixedEffects"]]},
 {"With the default MissingDataMethod, rows with missing values are excluded and recorded:",
  HoldComplete[gapFit = MixedEffectsModelFit[ReplacePart[data,
       {{4, 1} -> Missing["NotAvailable"], {9, 3} -> Missing["NotAvailable"]}],
      {1, time}, {{1}, subject}, {time, subject}];
    gapFit[{"ExcludedRowIndices", "MissingDataMethod"}]]},
 {"Use ConfidenceLevel to request 99% intervals:",
  HoldComplete[Lookup[MixedEffectsModelFit[data, {1, time}, {{1}, subject},
      {time, subject}, ConfidenceLevel -> .99]["ParameterTableEntries"],
    "ConfidenceInterval"]]},
 {"Use EvaluationMonitor to count evaluations of the marginal objective:",
  HoldComplete[Block[{count = 0}, MixedEffectsModelFit[data, {1, time}, {{1}, subject},
      {time, subject}, EvaluationMonitor :> count++]; count]]}}},
{"Applications", {
 {"Test whether subjects differ in slope by comparing with a random-intercept model. Both REML fits have the same fixed-effect terms, so their likelihoods are comparable:",
  HoldComplete[interceptFit = MixedEffectsModelFit[data, {1, time}, {{1}, subject},
      {time, subject}];
    statistic = 2 (fit["LogLikelihood"] - interceptFit["LogLikelihood"])]},
 {"The larger model has two more covariance parameters. Because the null value lies on the boundary of the parameter space, a chi-square reference distribution with 2 degrees of freedom is conservative:",
  HoldComplete[SurvivalFunction[ChiSquareDistribution[2], statistic]]},
 {"Compare separate least-squares slopes of each subject with the conditional slopes of the mixed model, which are shrunk toward the population slope:",
  HoldComplete[separate = Table[Coefficient[Fit[Cases[data, {t_, s, y_} :> {t, y}],
        {1, x}, x], x], {s, fit["GroupLevels"]["subject"]}];
    conditional = Table[fit["FixedEffects"]["time"] +
       fit["RandomEffects"]["subject"][s]["time"], {s, fit["GroupLevels"]["subject"]}];
    {Variance[separate], Variance[conditional]}]}}},
{"Properties & Relations", {
 {"For balanced data, the fixed effects of a random-intercept model equal ordinary least squares:",
  HoldComplete[{MixedEffectsModelFit[data, {1, time}, {{1}, subject},
       {time, subject}]["FixedEffects"],
    LinearModelFit[data[[All, {1, 3}]], x, x]["BestFitParameters"]}]},
 {"Predicting for an unobserved level is the same as predicting without random effects:",
  HoldComplete[{fit[3.5, "a new subject"], fit[3.5, "S04", IncludeRandomEffects -> False]}]},
 {"The population prediction is the fixed-effect design matrix times the fixed effects:",
  HoldComplete[Max[Abs[fit["PopulationPredictedResponse"] -
      fit["FixedEffectsDesignMatrix"] . Values[fit["FixedEffects"]]]]]}}},
{"Possible Issues", {
 {"When the data do not determine a covariance parameter, its estimate lies on the boundary of the parameter space. Here the estimated correlation is 1; the fit converges and is flagged as singular:",
  {defBoundary,
   HoldComplete[boundaryFit = MixedEffectsModelFit[boundaryData, {1, time},
       {{1, time}, subject}, {time, subject}];
     boundaryFit[{"Converged", "SingularFit", "RandomEffectCorrelationMatrices"}]]}},
 {"NewGroupAction -> \"Fail\" rejects a level that was not in the data:",
  HoldComplete[fit[3.5, "a new subject", NewGroupAction -> "Fail"]], "Message"},
 {"The variable list must name every column except the response:",
  HoldComplete[MixedEffectsModelFit[data, {1, time}, {{1}, subject}, {time}]], "Message"},
 {"MissingDataMethod -> \"Fail\" rejects incomplete data:",
  HoldComplete[MixedEffectsModelFit[ReplacePart[data, {4, 1} -> Missing["NotAvailable"]],
    {1, time}, {{1}, subject}, {time, subject}, MissingDataMethod -> "Fail"]], "Message"},
 {"Fits use machine precision. Another WorkingPrecision is reported and has no effect:",
  HoldComplete[MixedEffectsModelFit[data, {1, time}, {{1}, subject}, {time, subject},
     WorkingPrecision -> 30]["Converged"]], "Message"}}}}|>,

(* ================================================================== *)
"GeneralizedMixedEffectsModelFit" -> <|
"Initialization" -> {needs, defNormal, defBinary, defTrial, defCount, defPositive,
  defOver, defZero, defGaussian},
"AuditFit" -> HoldComplete[glmm],
"Basic" -> {
 {"Simulate binary responses of 14 subjects at 6 times. Each row is {time, subject, response}:",
  {defBinary, HoldComplete[Take[binaryData, 3]]}},
 {"Fit a logistic model with a random intercept for every subject:",
  HoldComplete[glmm = GeneralizedMixedEffectsModelFit[binaryData, {1, time},
     {{1}, subject}, {time, subject}, ExponentialFamily -> "Binomial"]]},
 {"The fixed effects on the logit scale and the standard deviation of the random intercepts:",
  HoldComplete[glmm[{"FixedEffects", "RandomEffectStandardDeviations"}]]},
 {"Predicted probabilities for a subject in the data and for a subject that was not observed:",
  HoldComplete[{glmm[2., "G03"], glmm[2., "a new subject"]}]},
 {"Probability curves of three subjects and of an unobserved subject (dashed):",
  HoldComplete[Plot[{glmm[t, "G01"], glmm[t, "G02"], glmm[t, "G05"],
     glmm[t, "a new subject"]}, {t, 0, 5},
    PlotStyle -> {Automatic, Automatic, Automatic, Dashed},
    AxesLabel -> {"time", "probability"}]]}},
"Sections" -> {
{"Scope", {
 {"Fit grouped binomial counts by giving the number of trials. Each row is {period, herd, size, events}:",
  {defTrial,
   HoldComplete[GeneralizedMixedEffectsModelFit[trialData, {1, period}, {{1}, herd},
      {period, herd, size}, ExponentialFamily -> "Binomial",
      Trials -> size][{"FixedEffects", "RandomEffectStandardDeviations"}]]}},
 {"Fit Poisson counts with an exposure offset. Each row is {dose, site, exposure, count}:",
  {defCount,
   HoldComplete[countFit = GeneralizedMixedEffectsModelFit[countData, {1, dose},
       {{1}, site}, {dose, site, exposure}, ExponentialFamily -> "Poisson",
       LinearOffsetFunction -> Log[exposure]];
     countFit[{"FixedEffects", "RandomEffectStandardDeviations"}]]}},
 {"Fit a positive continuous response with the Gamma family and a log link. The dispersion is estimated:",
  {defNormal, defPositive,
   HoldComplete[gammaFit = GeneralizedMixedEffectsModelFit[positiveData, {1, x},
       {{1}, batch}, {x, batch}, ExponentialFamily -> "Gamma", LinkFunction -> "Log"];
     gammaFit[{"FixedEffects", "Dispersion"}]]}}}},
{"Generalizations & Extensions", {
 {"Fit overdispersed counts with a negative binomial family. Its size parameter is estimated and reported in \"FamilyParameters\":",
  {defOver,
   HoldComplete[nbFit = GeneralizedMixedEffectsModelFit[overData, {1, dose}, {{1}, site},
       {dose, site}, ExponentialFamily -> "NegativeBinomial2", OptimizationStarts -> 1];
     nbFit[{"FixedEffects", "FamilyParameters"}]]}},
 {"Set every fourth count to zero and fit a zero-inflated Poisson family with a zero probability of 0.25:",
  {defZero,
   HoldComplete[zeroFit = GeneralizedMixedEffectsModelFit[zeroData, {1, dose}, {{1}, site},
       {dose, site}, ExponentialFamily -> ZeroInflatedFamily["Poisson", .25],
       OptimizationStarts -> 1];
     zeroFit[{"FixedEffects", "FamilyParameters"}]]}}}},
{"Options", {
 {"Adaptive Gauss-Hermite quadrature integrates over the random effects more accurately than the default Laplace approximation, at higher cost:",
  HoldComplete[quadratureFit = GeneralizedMixedEffectsModelFit[binaryData, {1, time},
      {{1}, subject}, {time, subject}, ExponentialFamily -> "Binomial",
      LikelihoodApproximation -> "AdaptiveGaussHermite", QuadratureOrder -> 9];
    {glmm["LogLikelihood"], quadratureFit["LogLikelihood"]}]},
 {"Use DispersionParameter to hold the size of a negative binomial family at a given value instead of estimating it:",
  HoldComplete[GeneralizedMixedEffectsModelFit[overData, {1, dose}, {{1}, site},
     {dose, site}, ExponentialFamily -> "NegativeBinomial2", DispersionParameter -> 2.5,
     OptimizationStarts -> 1]["FamilyParameters"]]}}},
{"Applications", {
 {"The odds ratio per unit of time with its 95% confidence interval:",
  HoldComplete[Exp[Lookup[glmm["ParameterTableEntries"][[2]],
     {"Estimate", "ConfidenceInterval"}]]]},
 {"The rate ratio per unit of dose in the Poisson model:",
  HoldComplete[Exp[Lookup[countFit["ParameterTableEntries"][[2]],
     {"Estimate", "ConfidenceInterval"}]]]}}},
{"Properties & Relations", {
 {"Population, conditional, and marginal predictions of the first observation. The population prediction sets the random effect to zero, the conditional prediction uses its conditional mode, and the marginal prediction averages the probability over the random-effect distribution:",
  HoldComplete[glmm[{"PopulationPredictedResponse", "ConditionalPredictedResponse",
      "MarginalPredictedResponse"}][[All, 1]]]},
 {"With the Gaussian family and identity link the Laplace approximation is exact, and the fit reproduces maximum likelihood in MixedEffectsModelFit:",
  {defGaussian,
   HoldComplete[{GeneralizedMixedEffectsModelFit[gaussianData, {1, time}, {{1}, subject},
        {time, subject}, ExponentialFamily -> "Gaussian"]["LogLikelihood"],
     MixedEffectsModelFit[gaussianData, {1, time}, {{1}, subject}, {time, subject},
        Method -> "ML"]["LogLikelihood"]}]}}}},
{"Possible Issues", {
 {"A quadrature grid larger than MaxQuadraturePoints is refused; the approximation is never changed silently:",
  HoldComplete[GeneralizedMixedEffectsModelFit[binaryData, {1, time}, {{1}, subject},
    {time, subject}, ExponentialFamily -> "Binomial",
    LikelihoodApproximation -> "AdaptiveGaussHermite", QuadratureOrder -> 15,
    MaxQuadraturePoints -> 10]], "Message"},
 {"Responses outside the support of the family are rejected:",
  HoldComplete[GeneralizedMixedEffectsModelFit[ReplacePart[binaryData, {1, 3} -> 2],
    {1, time}, {{1}, subject}, {time, subject}, ExponentialFamily -> "Binomial"]],
  "Message"}}}}|>,

(* ================================================================== *)
"NonlinearMixedEffectsModelFit" -> <|
"Initialization" -> {needs, defNormal, defGrowth},
"AuditFit" -> HoldComplete[growthFit],
"Basic" -> {
 {"Simulate growth of 10 subjects toward subject-specific asymptotes. Each row is {time, subject, response}:",
  {defNormal, defGrowth, HoldComplete[Take[growthData, 3]]}},
 {"Fit an asymptotic growth curve whose asymptote varies between subjects. The starting values identify the parameters of the model:",
  HoldComplete[growthFit = NonlinearMixedEffectsModelFit[growthData,
     asym (1 - Exp[-rate time]), {asym -> 90., rate -> .5}, {{asym}, subject},
     {time, subject}]]},
 {"The fixed effects, the standard deviation of the asymptote between subjects, and the residual standard deviation:",
  HoldComplete[growthFit[{"FixedEffects", "RandomEffectStandardDeviations",
     "ResidualStandardDeviation"}]]},
 {"Predict for a subject in the data and for a subject that was not observed:",
  HoldComplete[{growthFit[4., "S03"], growthFit[4., "a new subject"]}]},
 {"Compare the subject-specific curves with the data of three subjects:",
  HoldComplete[Show[ListPlot[Table[Cases[growthData, {t_, s, y_} :> {t, y}],
      {s, {"S01", "S02", "S03"}}]],
    Plot[{growthFit[t, "S01"], growthFit[t, "S02"], growthFit[t, "S03"]}, {t, 0, 8}],
    PlotRange -> All, AxesLabel -> {"time", "response"}]]}},
"Sections" -> {
{"Scope", {
 {"Let two parameters vary between subjects with an unrestricted covariance:",
  HoldComplete[bothFit = NonlinearMixedEffectsModelFit[growthData,
      asym (1 - Exp[-rate time]), {asym -> 90., rate -> .5}, {{asym, rate}, subject},
      {time, subject}];
    bothFit[{"RandomEffectStandardDeviations", "RandomEffectCorrelationMatrices"}]]},
 {"Give the parameters separate specifications to make their random effects uncorrelated:",
  HoldComplete[NonlinearMixedEffectsModelFit[growthData, asym (1 - Exp[-rate time]),
     {asym -> 90., rate -> .5}, {{{asym}, subject}, {{rate}, subject}},
     {time, subject}]["RandomEffectStandardDeviations"]]}}},
{"Generalizations & Extensions", {
 {"Use first-order autoregressive residuals with a given coefficient. Residual-correlation parameters are not estimated in nonlinear fits:",
  HoldComplete[correlatedFit = NonlinearMixedEffectsModelFit[growthData,
      asym (1 - Exp[-rate time]), {asym -> 90., rate -> .5}, {{asym}, subject},
      {time, subject}, ResidualCorrelation -> <|"Type" -> "AR1", "Phi" -> .3|>,
      ResidualGrouping -> subject, ResidualCovariate -> time];
    {growthFit["LogLikelihood"], correlatedFit["LogLikelihood"]}]},
 {"Let the residual standard deviation grow as a given power of time:",
  HoldComplete[NonlinearMixedEffectsModelFit[growthData, asym (1 - Exp[-rate time]),
     {asym -> 90., rate -> .5}, {{asym}, subject}, {time, subject},
     VarianceFunction -> <|"Type" -> "Power", "Power" -> .2|>,
     VarianceCovariate -> time]["FixedEffects"]]}}},
{"Options", {
 {"When a random effect enters the model nonlinearly, the default Laplace approximation and adaptive Gauss-Hermite quadrature give slightly different likelihoods. Let the rate vary between subjects:",
  HoldComplete[rateFit = NonlinearMixedEffectsModelFit[growthData,
      asym (1 - Exp[-rate time]), {asym -> 90., rate -> .5}, {{rate}, subject},
      {time, subject}];
    quadratureFit = NonlinearMixedEffectsModelFit[growthData,
      asym (1 - Exp[-rate time]), {asym -> 90., rate -> .5}, {{rate}, subject},
      {time, subject}, LikelihoodApproximation -> "AdaptiveGaussHermite",
      QuadratureOrder -> 5];
    {rateFit["LogLikelihood"], quadratureFit["LogLikelihood"]}]}}},
{"Applications", {
 {"Estimate the time at which the population curve reaches 90% of its asymptote, Log[10]/rate, with a delta-method standard error:",
  HoldComplete[rateEstimate = growthFit["FixedEffects"]["rate"];
    rateVariance = growthFit["FixedEffectCovariance"][[2, 2]];
    {Log[10.]/rateEstimate, Log[10.]/rateEstimate^2 Sqrt[rateVariance]}]}}},
{"Properties & Relations", {
 {"The model expression and its parameters are stored in the fit:",
  HoldComplete[growthFit[{"ModelExpression", "ParameterSymbols"}]]},
 {"The asymptote enters the model linearly, so the Laplace approximation is exact for its random effect and adaptive Gauss-Hermite quadrature gives the same likelihood:",
  HoldComplete[{growthFit["LogLikelihood"],
    NonlinearMixedEffectsModelFit[growthData, asym (1 - Exp[-rate time]),
      {asym -> 90., rate -> .5}, {{asym}, subject}, {time, subject},
      LikelihoodApproximation -> "AdaptiveGaussHermite",
      QuadratureOrder -> 5]["LogLikelihood"]}]},
 {"A model that is linear in its parameters reproduces the maximum-likelihood fit of MixedEffectsModelFit:",
  HoldComplete[{NonlinearMixedEffectsModelFit[growthData, a + b time,
       {a -> 40., b -> 8.}, {{a}, subject}, {time, subject}]["LogLikelihood"],
    MixedEffectsModelFit[growthData, {1, time}, {{1}, subject}, {time, subject},
       Method -> "ML"]["LogLikelihood"]}]}}},
{"Possible Issues", {
 {"Every symbol of the model must be a parameter with a starting value or a variable:",
  HoldComplete[NonlinearMixedEffectsModelFit[growthData,
    asym (1 - Exp[-rate time]) + shift, {asym -> 90., rate -> .5}, {{asym}, subject},
    {time, subject}]], "Message"},
 {"Residual-correlation and variance-function parameters cannot be Automatic:",
  HoldComplete[NonlinearMixedEffectsModelFit[growthData, asym (1 - Exp[-rate time]),
    {asym -> 90., rate -> .5}, {{asym}, subject}, {time, subject},
    ResidualCorrelation -> {"AR1", Automatic}, ResidualGrouping -> subject,
    ResidualCovariate -> time]], "Message"}}}}|>,

(* ================================================================== *)
"MixedEffectsModel" -> <|
"Initialization" -> {needs, defData, defFit},
"AuditFit" -> HoldComplete[fit],
"Basic" -> {
 {"Fit a model to repeated measurements of 12 subjects. Each row is {time, subject, response}:",
  {defData,
   HoldComplete[fit = MixedEffectsModelFit[data, {1, time}, {{1, time}, subject},
      {time, subject}]]}},
 {"Extract a property:", HoldComplete[fit["FixedEffects"]]},
 {"Extract several properties at once:", HoldComplete[fit[{"LogLikelihood", "AIC", "BIC"}]]},
 {"Predict from positional values or from an association:",
  HoldComplete[{fit[3.5, "S04"], fit[<|time -> 3.5, subject -> "S04"|>]}]},
 {"Plot the conditional residuals against the conditional fitted values:",
  HoldComplete[ListPlot[Transpose[{fit["ConditionalPredictedResponse"], fit["Residuals"]}],
    AxesLabel -> {"fitted", "residual"}]]}},
"Sections" -> {
{"Scope", {
 {"The number of available properties and the first few of them:",
  HoldComplete[{Length[fit["Properties"]], Take[fit["Properties"], 8]}]},
 {"Estimates, standard errors, and confidence intervals of the fixed effects:",
  HoldComplete[KeyTake[#, {"Parameter", "Estimate", "StandardError",
      "ConfidenceInterval"}] & /@ fit["ParameterTableEntries"]]},
 {"Conditional modes of the random effects of two subjects:",
  HoldComplete[KeyTake[fit["RandomEffects"]["subject"], {"S01", "S02"}]]},
 {"Variance components:", HoldComplete[fit["VarianceComponents"]]},
 {"Convergence diagnostics:",
  HoldComplete[KeyTake[fit["ConvergenceReport"], {"Converged",
     "ScaledProjectedGradientNorm", "ConvergenceTolerance", "OptimizerMethod"}]]},
 {"Design matrices are available for further computation:",
  HoldComplete[Dimensions /@ fit[{"FixedEffectsDesignMatrix",
      "RandomEffectsDesignMatrix"}]]}}},
{"Options", {
 {"With IncludeRandomEffects -> False, the prediction for a known level uses the fixed effects only:",
  HoldComplete[{fit[3.5, "S04"], fit[3.5, "S04", IncludeRandomEffects -> False]}]},
 {"By default an unobserved level receives the population prediction. NewGroupAction -> \"Fail\" rejects it:",
  HoldComplete[fit[3.5, "a new subject", NewGroupAction -> "Fail"]], "Message"}}},
{"Properties & Relations", {
 {"\"Residuals\" are the responses minus the conditional predictions:",
  HoldComplete[Max[Abs[fit["Residuals"] -
      (data[[All, 3]] - fit["ConditionalPredictedResponse"])]]]},
 {"\"VarianceComponents\" combines the random-effect covariances with the residual variance:",
  HoldComplete[fit["VarianceComponents"] ===
    Join[fit["RandomEffectCovariances"], <|"Residual" -> fit["ResidualVariance"]|>]]}}},
{"Possible Issues", {
 {"An unknown property name gives a message:", HoldComplete[fit["Slopes"]], "Message"},
 {"A prediction needs a value for every variable of the model:",
  HoldComplete[fit[3.5]], "Message"}}}}|>,

(* ================================================================== *)
"MixedEffectsFamily" -> <|
"Initialization" -> {needs, defCount},
"Basic" -> {
 {"List the available response families:", HoldComplete[MixedEffectsFamily[]]},
 {"A family is a validated Association. Show some of its entries:",
  HoldComplete[KeyTake[MixedEffectsFamily["Gamma"], {"Family", "DefaultLink",
     "DispersionEstimated", "OffsetScale"}]]},
 {"Set a family-specific parameter:",
  HoldComplete[negativeBinomial = MixedEffectsFamily[<|"Family" -> "NegativeBinomial2",
       "Size" -> 2.5|>];
    negativeBinomial["Parameters"]]},
 {"Plot the variance as a function of the mean for the Poisson family and for this negative binomial family:",
  HoldComplete[Plot[{MixedEffectsFamily["Poisson"]["VarianceFunction"][mu],
     negativeBinomial["VarianceFunction"][mu]}, {mu, 0, 8},
    AxesLabel -> {"mean", "variance"}]]}},
"Sections" -> {
{"Scope", {
 {"Choose a link other than the default. \"Name\" is the link in use:",
  HoldComplete[KeyTake[MixedEffectsFamily["Binomial", LinkFunction -> "Probit"],
    {"Family", "DefaultLink", "Name"}]]},
 {"Evaluate the link and the inverse link of a family:",
  HoldComplete[With[{family = MixedEffectsFamily["Poisson"]},
    {family["Link"][2.], family["InverseLink"][Log[2.]]}]]},
 {"A zero-inflated family adds extra zeros with a given probability:",
  HoldComplete[KeyTake[ZeroInflatedFamily["Poisson", .2], {"Family", "Parameters"}]]},
 {"A hurdle family models zeros separately from a zero-truncated count family:",
  HoldComplete[KeyTake[HurdleFamily[<|"Family" -> "NegativeBinomial2", "Size" -> 3.|>, .1],
    {"Family", "Parameters"}]]}}},
{"Applications", {
 {"Use a family in a fit of Poisson counts with an exposure offset. Each row is {dose, site, exposure, count}:",
  {defCount,
   HoldComplete[GeneralizedMixedEffectsModelFit[countData, {1, dose}, {{1}, site},
      {dose, site, exposure}, ExponentialFamily -> MixedEffectsFamily["Poisson"],
      LinearOffsetFunction -> Log[exposure]]["FixedEffects"]]}}}},
{"Properties & Relations", {
 {"The NegativeBinomial2 family has variance mu + mu^2/size:",
  HoldComplete[{negativeBinomial["VarianceFunction"][3.], 3. + 3.^2/2.5}]}}},
{"Possible Issues", {
 {"An invalid zero-inflation probability returns a Failure object:",
  HoldComplete[ZeroInflatedFamily["Poisson", 1.2]], "Failure"},
 {"An unknown family name returns a Failure object:",
  HoldComplete[MixedEffectsFamily["Tweedie"]], "Failure"}}}}|>,

(* ================================================================== *)
"NestedGrouping" -> <|
"Initialization" -> {needs, defNested},
"Basic" -> {
 {"NestedGrouping is inert until a fitting function substitutes the values of a row:",
  HoldComplete[NestedGrouping[site, subject]]},
 {"Create measurements of 3 subjects at each of 4 sites. Subjects are numbered 1 to 3 within every site, so the same number at two sites denotes two different subjects. Each row is {time, site, subject, response}:",
  {defNested, HoldComplete[Take[nestedData, 3]]}},
 {"Fit a random intercept for every site and for every subject within a site:",
  HoldComplete[nestedFit = MixedEffectsModelFit[nestedData, {1, time},
     {{{1}, site}, {{1}, NestedGrouping[site, subject]}}, {time, site, subject}]]},
 {"There are 4 site levels and 12 subject-within-site levels:",
  HoldComplete[Length /@ nestedFit["GroupLevelsByFactor"]]},
 {"The standard deviations of the two sets of random intercepts:",
  HoldComplete[nestedFit["RandomEffectStandardDeviations"]]},
 {"Plot the 12 trajectories, colored by site:",
  HoldComplete[ListLinePlot[Flatten[Table[Cases[nestedData, {t_, s, p, y_} :> {t, y}],
      {s, 4}, {p, 3}], 1],
    PlotStyle -> Flatten[Table[ColorData[97][s], {s, 4}, {p, 3}]],
    AxesLabel -> {"time", "response"}]]}},
"Sections" -> {
{"Scope", {
 {"A prediction needs a value for every constituent variable:",
  HoldComplete[nestedFit[2., 1, 3]]},
 {"A subject number that was not observed at a known site receives the random effect of the site only:",
  HoldComplete[{nestedFit[2., 1, 7],
    nestedFit["FixedEffects"]["1"] + 2. nestedFit["FixedEffects"]["time"] +
     nestedFit["RandomEffects"]["site"][1]["1"]}]}}},
{"Properties & Relations", {
 {"Without NestedGrouping, the subject numbers are read as the same 3 subjects at every site. This is a crossed model with a different likelihood:",
  HoldComplete[crossedFit = MixedEffectsModelFit[nestedData, {1, time},
      {{{1}, site}, {{1}, subject}}, {time, site, subject}];
    {Length /@ crossedFit["GroupLevelsByFactor"], crossedFit["LogLikelihood"],
     nestedFit["LogLikelihood"]}]},
 {"Nesting is equivalent to a single grouping variable with a unique label for every subject:",
  HoldComplete[labeledData = {#[[1]], #[[2]],
       ToString[#[[2]]] <> "/" <> ToString[#[[3]]], #[[4]]} & /@ nestedData;
    labeledFit = MixedEffectsModelFit[labeledData, {1, time},
      {{{1}, site}, {{1}, unit}}, {time, site, unit}];
    {labeledFit["LogLikelihood"], nestedFit["LogLikelihood"]}]}}},
{"Possible Issues", {
 {"Omitting a constituent variable from a prediction gives a message:",
  HoldComplete[nestedFit[2., 1]], "Message"}}}}|>

|>]

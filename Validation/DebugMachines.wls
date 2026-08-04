validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[validationDirectory];
{t, Null} = AbsoluteTiming[Get[FileNameJoin[{validationDirectory, "ValidationUtilities.wl"}]]];
Print["validation utilities: ", t];
{t, Null} = AbsoluteTiming[Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]]];
Print["public API load: ", t];
ClearAll[worker, machine];
data = Rest@validationReadCSV[FileNameJoin[{validationDirectory,
  "AdditionalData", "machines.csv"}]];
settings = Association[Options[MixedEffectsModelFit]];
settings[Method] = "REML";
{t, prep} = AbsoluteTiming[gaussianPreprocessData[data, {worker, machine}, <|
  "MissingDataMethod" -> "Exclude", "Weights" -> Automatic,
  "LinearOffsetFunction" -> None|>]]; Print["preprocess: ", t];
{t, x} = AbsoluteTiming[paEvaluateFixedDesign[
  {1, Boole[machine == "B"], Boole[machine == "C"]}, prep["Rules"]]];
Print["fixed design: ", t];
{t, structures} = AbsoluteTiming[paBuildRandomStructures[{{1}, worker}, prep["Rules"]]];
Print["random structures: ", t];
z = paSparseColumnJoin[Lookup[structures, "DesignMatrix"]];
{t, initialInfo} = AbsoluteTiming[paGaussianInitial[x, prep["AdjustedResponse"], structures]];
Print["initialization: ", t];
theta0 = initialInfo["Theta"]; sigma0 = initialInfo["Sigma"];
lambda = paBuildLambda[theta0, structures];
{t, residual} = AbsoluteTiming[paBuildResidualBlocks[settings, prep, sigma0, structures]];
Print["residual blocks: ", t];
{elapsed, evaluation} = AbsoluteTiming[gaussianWhitenedObjective[x,
  prep["AdjustedResponse"], z, lambda, residual, True]];
Print["rows=", Length[data], "; theta0=", InputForm[theta0],
  "; sigma0=", sigma0, "; objectiveSeconds=", elapsed];
Print[InputForm[KeyTake[evaluation, {"NegativeLogLikelihood", "Beta",
  "FixedEffectCovariance", "QuadraticForm"}]]];
Exit[0];

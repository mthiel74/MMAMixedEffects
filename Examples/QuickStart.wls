packageRoot = DirectoryName[DirectoryName[$InputFileName]];
Get[FileNameJoin[{packageRoot, "Kernel", "PublicAPI.wl"}]];

SeedRandom[42];
data = Flatten[
  Table[
    With[{individualIntercept = RandomVariate[NormalDistribution[0., 1.]]},
      Table[{time, id,
        10. + 2. time + individualIntercept +
          RandomVariate[NormalDistribution[0., .5]]},
        {time, 0., 5.}]
    ],
    {id, 1, 12}
  ], 1];

fit = MixedEffectsModelFit[
  data,
  {1, time},
  {{1}, id},
  {time, id},
  Method -> "REML"
];

Print["Fixed effects: ", fit["FixedEffects"]];
Print["Random-effect variance: ", fit["RandomEffectCovariances"]];
Print["Residual standard deviation: ", fit["ResidualStandardDeviation"]];
Print["Prediction for time 3 in group 1: ", fit[{3., 1}]];

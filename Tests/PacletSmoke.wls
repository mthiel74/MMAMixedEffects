root = FileNameJoin[{DirectoryName[$InputFileName], ".."}];
loaded = PacletDirectoryLoad[root];
Needs["MMAMixedEffects`"];
Print["Paclet directory loaded: ", loaded];
available = And @@ (NameQ /@ {
  "MMAMixedEffects`MixedEffectsModelFit",
  "MMAMixedEffects`GeneralizedMixedEffectsModelFit",
  "MMAMixedEffects`NonlinearMixedEffectsModelFit",
  "MMAMixedEffects`MixedEffectsModel",
  "MMAMixedEffects`MixedEffectsFamily",
  "MMAMixedEffects`NestedGrouping"});
Print["Gaussian, generalized, nonlinear, family, fitted-model, and nesting symbols available: ", available];
If[available, Exit[0], Exit[1]];

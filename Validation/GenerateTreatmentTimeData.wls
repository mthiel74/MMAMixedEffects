validationDirectory = DirectoryName[ExpandFileName[$InputFileName]];
dataDirectory = FileNameJoin[{validationDirectory, "Data"}];
If[!DirectoryQ[dataDirectory], CreateDirectory[dataDirectory]];

(* A reproducible longitudinal trial with patient-level randomization.
   Random patient intercepts induce within-patient dependence. Conditional on
   those intercepts, the observation errors are independent Gaussian draws. *)
BlockRandom[
  SeedRandom[6, Method -> "MersenneTwister"];
  patientIntercepts = RandomVariate[NormalDistribution[0., 2.2], 24];
  iidErrors = RandomVariate[NormalDistribution[0., .55], {24, 6}];
];

rows = Flatten[Table[
  With[{treatment = Boole[OddQ[patientIndex]]},
    Table[
      {N[visit], treatment,
        "P" <> IntegerString[patientIndex, 10, 2],
        N[10. + .35 visit - .20 treatment +
          .30 treatment visit + patientIntercepts[[patientIndex]] +
          iidErrors[[patientIndex, visit + 1]]]},
      {visit, 0, 5}
    ]
  ],
  {patientIndex, 24}
], 1];

output = FileNameJoin[{dataDirectory, "treatment-time-iid.csv"}];
Export[output, Prepend[rows, {"time", "treatment", "patient", "response"}],
  "CSV"];
Print["Saved ", output, " with ", Length[rows], " observations."];
Print["Patient intercept variance (realized): ", Variance[patientIntercepts]];
Print["IID residual variance (realized): ", Variance[Flatten[iidErrors]]];
Exit[0];

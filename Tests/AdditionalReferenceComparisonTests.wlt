testDirectory = DirectoryName[$TestFileName];
comparisonFile = FileNameJoin[{testDirectory, "..", "Validation",
  "additional-reference-comparison.csv"}];
comparisonRaw = Import[comparisonFile, "CSV"];
comparisonRows = AssociationThread[First[comparisonRaw], #] & /@ Rest[comparisonRaw];

comparisonPass[example_String] := With[
  {row = SelectFirst[comparisonRows, Lookup[#, "Example", ""] === example &, Missing[]]},
  AssociationQ[row] && MemberQ[{"PASS", "QUALIFIED_PASS"},
    Lookup[row, "Status", "FAIL"]] &&
    MemberQ[{True, "True", "TRUE"}, Lookup[row, "Converged", False]]
];

VerificationTest[comparisonPass["machines-worker-block"], True,
  TestID -> "additional-reference-machines-worker-block"]
VerificationTest[comparisonPass["oats-split-plot"], True,
  TestID -> "additional-reference-oats-split-plot"]
VerificationTest[comparisonPass["pixel-nested-slopes"], True,
  TestID -> "additional-reference-pixel-nested-slopes"]
VerificationTest[comparisonPass["ovary-ar1"], True,
  TestID -> "additional-reference-ovary-ar1"]
VerificationTest[comparisonPass["wafer-deep-nesting"], True,
  TestID -> "additional-reference-wafer-deep-nesting"]
VerificationTest[comparisonPass["dietox-pig-growth"], True,
  TestID -> "additional-reference-dietox-pig-growth"]

VerificationTest[comparisonPass["cbpp-proportion-weights"], True,
  TestID -> "additional-reference-cbpp-proportion-weights"]
VerificationTest[comparisonPass["cbpp-observation-overdispersion"], True,
  TestID -> "additional-reference-cbpp-observation-overdispersion"]
VerificationTest[comparisonPass["glmmadaptive-binary"], True,
  TestID -> "additional-reference-glmmadaptive-binary"]
VerificationTest[comparisonPass["glmmadaptive-poisson"], True,
  TestID -> "additional-reference-glmmadaptive-poisson"]
VerificationTest[comparisonPass["salamanders-nb2"], True,
  TestID -> "additional-reference-salamanders-nb2"]
VerificationTest[comparisonPass["salamanders-poisson"], True,
  TestID -> "additional-reference-salamanders-poisson"]

VerificationTest[comparisonPass["co2-asymptotic-uptake"], True,
  TestID -> "additional-reference-co2-asymptotic-uptake"]
VerificationTest[comparisonPass["indometh-biexponential"], True,
  TestID -> "additional-reference-indometh-biexponential"]
VerificationTest[comparisonPass["muscle-michaelis-menten"], True,
  TestID -> "additional-reference-muscle-michaelis-menten"]
VerificationTest[comparisonPass["theoph-oral-pk"], True,
  TestID -> "additional-reference-theoph-oral-pk"]
VerificationTest[comparisonPass["dnase-logistic-boundary"], True,
  TestID -> "additional-reference-dnase-logistic-boundary"]
VerificationTest[comparisonPass["chickweight-logistic-growth"], True,
  TestID -> "additional-reference-chickweight-logistic-growth"]

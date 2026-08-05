(* Populate the official Paclet Resource Definition Notebook created by the
   existing-paclet converter. This deliberately leaves the converter-owned
   manifest, guide chooser, category chooser, and submission controls intact. *)

If[Length[$ScriptCommandLine] < 3,
  Print["Usage: wolframscript -file PopulateResourceDefinition.wls /path/to/ResourceDefinition.nb /path/to/hero.png"];
  Exit[2]
];

definition = ExpandFileName[$ScriptCommandLine[[-2]]];
heroPath = ExpandFileName[Last[$ScriptCommandLine]];
If[!FileExistsQ[definition] || !FileExistsQ[heroPath],
  Print["Missing definition notebook or hero image."]; Exit[3]];

notebook = Quiet[Check[Get[definition], $Failed]];
heroImage = Quiet[Import[heroPath]];
If[Head[notebook] =!= Notebook || heroImage === $Failed,
  Print["Could not read definition notebook or hero image. Notebook head: ",
    Head[notebook], "; hero head: ", Head[heroImage]]; Exit[4]];

groupName[Cell[CellGroupData[{header_Cell, ___}, ___], ___]] :=
  FirstCase[header,
    HoldPattern["TemplateGroupName" -> name_] :> name,
    Missing["NotFound"], Infinity];
groupName[_] := Missing["NotFound"];

replaceGroup[expression_, name_String, newCells_List] :=
  expression /. group : Cell[CellGroupData[{header_Cell, ___}, state___], options___] /;
      groupName[group] === name :>
    Cell[CellGroupData[Join[{header}, newCells], state], options];

inputCell[held_HoldComplete] :=
  Cell[BoxData[ToBoxes[held /. HoldComplete -> HoldForm, StandardForm]], "Input"];
outputCell[expression_] := Cell[BoxData[ToBoxes[expression, StandardForm]], "Output"];

initialization = FirstCase[notebook,
  group_Cell /; groupName[group] === "ExampleInitialization" :> group,
  Missing["NotFound"], Infinity];

notebook = replaceGroup[notebook, "HeroImage", {
  Cell[BoxData[ToBoxes[heroImage, StandardForm]], "Input"]
}];

notebook = replaceGroup[notebook, "LongDescription", {
  Cell["MMAMixedEffects extends the fitted-model workflow familiar from LinearModelFit and GeneralizedLinearModelFit to clustered, longitudinal, nested, and crossed data. Models use ordinary Wolfram expressions rather than R-style formulas, and fitted objects expose Wolfram-style properties and prediction by function application. No R, Python, cloud account, server, or API is required for fitting.", "Text"]
}];

notebook = replaceGroup[notebook, "Details", {
  Cell["Fit Gaussian linear mixed models by ML or REML, generalized mixed models by Laplace or adaptive Gauss-Hermite quadrature, and nonlinear mixed models from symbolic Wolfram expressions.", "Notes"],
  Cell["Random-effect specifications support correlated or independent random slopes, multiple crossed factors, and explicit nested grouping. Gaussian models additionally support residual correlation structures, heteroscedastic variance functions, weights, offsets, missing-row auditing, and Satterthwaite or Kenward-Roger inference.", "Notes"],
  Cell["The release includes 275 focused Wolfram verification tests plus live reference comparisons with lme4, nlme, glmmTMB, lmerTest, pbkrtest, and statsmodels. External languages are optional validation tools and are never called by a fitting function.", "Notes"],
  Cell["The installed guide and six reference pages document usage syntax, detailed behavior, fitted-model properties, diagnostics, applications, and evaluated examples.", "Notes"]
}];

exampleCells = DeleteCases[{
  initialization,
  Cell["Basic Examples", "Subsection"],
  Cell["Fit repeated measurements with a patient random intercept using ordinary Wolfram expressions:", "Text"],
  inputCell[HoldComplete[
    patientData = Flatten[Table[Table[{N[t], "P" <> ToString[i],
      10. + .35 t + 1.2 Sin[i] + .15 Cos[t + i]}, {t, 0, 4}],
      {i, 1, 8}], 1];
    fit = MarcoThiel`MMAMixedEffects`MixedEffectsModelFit[
      patientData, {1, time}, {{1}, patient}, {time, patient},
      Method -> "REML"];
    fit[{"FixedEffects", "ResidualVariance", "Converged"}]
  ]],
  outputCell[<|"FixedEffects" -> <|"1" -> 10.23, "time" -> .35|>,
    "ResidualVariance" -> .011, "Converged" -> True|>],
  Cell["Nested and crossed designs", "Subsection"],
  Cell["A list of random specifications adds grouping factors; NestedGrouping makes a hierarchy explicit:", "Text"],
  inputCell[HoldComplete[
    nested = MarcoThiel`MMAMixedEffects`MixedEffectsModelFit[
      data, {1, time}, {{{1}, site},
        {{1}, MarcoThiel`MMAMixedEffects`NestedGrouping[site, patient]}},
      {time, site, patient}]
  ]],
  inputCell[HoldComplete[
    crossed = MarcoThiel`MMAMixedEffects`MixedEffectsModelFit[
      data, {1, x}, {{{1}, subject}, {{1}, item}},
      {x, subject, item}]
  ]],
  Cell["Generalized and nonlinear models", "Subsection"],
  Cell["Use an explicit response family for events or counts, or give a symbolic nonlinear mean expression and starting values:", "Text"],
  inputCell[HoldComplete[
    eventFit = MarcoThiel`MMAMixedEffects`GeneralizedMixedEffectsModelFit[
      eventData, {1, treatment}, {{1}, patient},
      {treatment, patient}, ExponentialFamily -> "Binomial"]
  ]],
  inputCell[HoldComplete[
    growthFit = MarcoThiel`MMAMixedEffects`NonlinearMixedEffectsModelFit[
      growthData, asym/(1 + Exp[(xmid - age)/scal]),
      {asym -> 200., xmid -> 725., scal -> 350.},
      {{asym}, tree}, {age, tree}]
  ]],
  Cell["Inspect fit[\"ConvergenceReport\"], fit[\"SingularFit\"], fit[\"Warnings\"], the grouping levels, residual structure, and prediction target before interpreting a result.", "Text"]
}, _Missing];
notebook = replaceGroup[notebook, "ExampleNotebook", exampleCells];

notebook = replaceGroup[notebook, "Contributed By", {
  Cell["Marco Thiel", "Text"]
}];
notebook = replaceGroup[notebook, "SourceControlURL", {
  Cell["https://github.com/mthiel74/MMAMixedEffects", "Text"]
}];
notebook = replaceGroup[notebook, "Keywords", {
  Sequence @@ (Cell[#, "Item"] & /@ {
    "mixed effects", "multilevel models", "hierarchical models",
    "repeated measures", "longitudinal data", "GLMM",
    "nonlinear mixed models", "REML", "Laplace approximation",
    "adaptive Gauss-Hermite quadrature", "Satterthwaite", "Kenward-Roger"})
}];
notebook = replaceGroup[notebook, "CompatibilityWolframLanguageVersionRequired", {
  Cell["13.0+", "Text"]
}];
notebook = replaceGroup[notebook, "Disclosures", {
  Cell["No network service, API, Wolfram Cloud account, parallel kernel, subkernel, or GPU is used while fitting models.", "Item"],
  Cell["Optional validation scripts invoke local R or Python installations only when run explicitly by the user.", "Item"],
  Cell["Documentation and validation examples import data files bundled with the paclet.", "Item"],
  Cell["ProgressReporting may create a temporary notebook progress panel; it does not persistently modify the front end.", "Item"]
}];
notebook = replaceGroup[notebook, "Author Notes", {
  Cell["The clinical character Maya and all patient measurements in the Community article are original fictional and synthetic material created for this project. Public benchmark datasets are attributed in THIRD_PARTY_DATA.md with their upstream package versions and licences.", "Text"]
}];

(* Store the main-guide and category choices in the converter-owned controls so
   the notebook is complete even when populated without an interactive front
   end.  These are the same values the chooser widgets write. *)
notebook = notebook /. Cell[box_, "MainGuideChooser", options___] :>
  Cell[box, "MainGuideChooser",
    Sequence @@ DeleteCases[{options}, TaggingRules -> _],
    TaggingRules -> {"Refreshing" -> False, "Relative" -> True,
      "MainGuidePageString" ->
        "Documentation/English/Guides/MMAMixedEffects.nb"}];

selectedCategories = {
  "Data Manipulation & Analysis",
  "Scientific and Medical Data & Computation",
  "Symbolic & Numeric Computation"
};
notebook = notebook /. CheckboxBox[False, {False, category_String}, options___] /;
    MemberQ[selectedCategories, category] :>
  CheckboxBox[category, {False, category}, options];

Put[notebook, definition];
Print["Populated Resource Definition Notebook: ", definition];
Print["Remaining default-content markers: ",
  StringCount[Import[definition, "Text"], "DefaultContent"]];
Exit[0];

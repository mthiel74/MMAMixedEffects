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
If[Head[notebook] =!= Notebook || Head[heroImage] =!= Image,
  Print["Could not read definition notebook or hero image is not a single ",
    "Image (animated GIFs import as frame lists). Notebook head: ",
    Head[notebook], "; hero head: ", Head[heroImage]]; Exit[4]];

(* A definition notebook copied from an earlier release retains both the
   converter-owned directory chooser and an initialization-cell path.  Point
   every exact occurrence of that former root at the directory containing the
   current definition notebook before populating any web content. *)
candidateRoot = ExpandFileName[FileNameDrop[definition]];
previousRoot = FirstCase[notebook,
  HoldPattern["PacletDirectory" -> path_String] :> path,
  Missing["NotFound"], Infinity];
If[StringQ[previousRoot] && previousRoot =!= candidateRoot,
  notebook = notebook /. previousRoot -> candidateRoot];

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
  Cell[BoxData[ToBoxes[held /. HoldComplete -> HoldForm, StandardForm] /.
    TagBox[boxes_, HoldForm] :> boxes], "Input"];
outputCell[expression_] := Cell[BoxData[ToBoxes[expression, StandardForm]], "Output"];

initialization = FirstCase[notebook,
  group_Cell /; groupName[group] === "ExampleInitialization" :> group,
  Missing["NotFound"], Infinity];
(* Some converter versions leave this exact placeholder in the generated
   initialization cell.  Replace only that RowBox string; traversing every
   string in the notebook would also rewrite held stylesheet programs. *)
initialization = initialization /. {
  "\"MyPublisherID`MyPaclet`\"" ->
    "\"MarcoThiel`MMAMixedEffects`\"",
  "MyPublisherID`MyPaclet`" -> "MarcoThiel`MMAMixedEffects`",
  HoldPattern[RowBox[{"PacletDirectoryLoad", "[", _, "]"}]] :>
    RowBox[{"PacletDirectoryLoad", "[",
      "\"" <> candidateRoot <> "\"", "]"}]
};

notebook = replaceGroup[notebook, "HeroImage", {
  Cell[BoxData[ToBoxes[heroImage, StandardForm]], "Input"]
}];

notebook = replaceGroup[notebook, "LongDescription", {
  Cell["MMAMixedEffects extends the fitted-model workflow familiar from LinearModelFit and GeneralizedLinearModelFit to clustered, longitudinal, nested, and crossed data. Models use ordinary Wolfram expressions rather than R-style formulas, and fitted objects expose Wolfram-style properties and prediction by function application. No R, Python, cloud account, server, or API is required for fitting.", "Text"]
}];

notebook = replaceGroup[notebook, "Details", {
  Cell["New in 1.2.5: fits with independent residuals now scale linearly in the number of observations (a 2,000-row random-intercept fit drops from about two minutes to about one second), generalized and nonlinear fits are several times faster, the documented list short forms for an estimated AR(1) correlation or power variance function now fit, user aborts stop a fit, and loading or fitting no longer creates symbols in the user's context. A defect that could terminate the kernel during nonlinear fits is removed. Every example on the six reference pages is now self-contained and was evaluated when the documentation was built. Estimates agree with 1.2.4 to optimizer tolerance.", "Notes"],
  Cell["Fit Gaussian linear mixed models by ML or REML, generalized mixed models by Laplace or adaptive Gauss-Hermite quadrature, and nonlinear mixed models from symbolic Wolfram expressions.", "Notes"],
  Cell["Random-effect specifications support correlated or independent random slopes, multiple crossed factors, and explicit nested grouping. Gaussian models additionally support residual correlation structures, heteroscedastic variance functions, weights, offsets, missing-row auditing, and Satterthwaite or Kenward-Roger inference.", "Notes"],
  Cell["The release includes 342 focused Wolfram verification tests plus live reference comparisons with lme4, nlme, glmmTMB, lmerTest, pbkrtest, and statsmodels. External languages are optional validation tools and are never called by a fitting function.", "Notes"],
  Cell["The installed guide and six reference pages document usage syntax, detailed behavior, fitted-model properties, diagnostics, applications, and evaluated examples.", "Notes"]
}];

exampleCells = DeleteCases[{
  initialization,
  Cell["What's new in version 1.2.5", "Subsection"],
  Cell["Version 1.2.5 is a performance and robustness release. Independent-residual Gaussian fits are linear-time, core generalized families and smooth nonlinear models are evaluated as whole vectors, and each fast path is tested against the reference path it replaces. It also fixes the documented list forms for estimated residual parameters, residual blocks for list-valued group labels, abort handling, and symbol leakage into the user's context, and adds messages for variables that already have values and for calls that match no definition. Nonlinear fits no longer perform the dense-vector by sparse-matrix products that could terminate the kernel in Wolfram 15.0.1. A quadrature grid above its limit now fails with a message instead of returning an unfitted model, prediction options are accepted after positional values, a core family built by the family constructor is accepted by the generalized fitting function, and fits whose random-effect correlation is numerically one are flagged as singular. The reference pages were rebuilt from examples that are evaluated during the build.", "Text"],
  Cell["Basic Examples", "Subsection"],
  Cell["Fit repeated measurements with a patient random intercept using ordinary Wolfram expressions. The synthetic patientData is a smooth deterministic function of time and patient index, so the output is exactly reproducible; the fitted variance components quantify deviation from a linear-in-time model rather than measurement noise:", "Text"],
  inputCell[HoldComplete[
    patientData = Flatten[Table[Table[{N[t], "P" <> ToString[i],
      10. + .35 t + 1.2 Sin[i] + .15 Cos[t + i]}, {t, 0, 4}],
      {i, 1, 8}], 1];
    fit = MarcoThiel`MMAMixedEffects`MixedEffectsModelFit[
      patientData, {1, time}, {{1}, patient}, {time, patient},
      Method -> "REML"];
    fit[{"FixedEffects", "ResidualVariance", "Converged"}]
  ]],
  outputCell[<|"FixedEffects" -> <|"1" -> 10.22, "time" -> .35|>,
    "ResidualVariance" -> .013, "Converged" -> True|>],
  Cell["Nested and crossed designs", "Subsection"],
  Cell["A list of random specifications adds grouping factors; NestedGrouping makes a clinic/patient hierarchy explicit:", "Text"],
  inputCell[HoldComplete[
    clinicData = Flatten[Table[{N[t], "C" <> ToString[c],
      "P" <> ToString[c] <> ToString[p],
      4. + .3 t + .6 Sin[c] + .4 Sin[c + 2 p] + .1 Cos[t + p]},
      {c, 1, 3}, {p, 1, 3}, {t, 0, 3}], 2];
    nested = MarcoThiel`MMAMixedEffects`MixedEffectsModelFit[
      clinicData, {1, time}, {{{1}, clinic},
        {{1}, MarcoThiel`MMAMixedEffects`NestedGrouping[clinic, patient]}},
      {time, clinic, patient}];
    nested["Converged"]
  ]],
  outputCell[True],
  Cell["Crossed subject and item factors use one random specification per grouping variable:", "Text"],
  inputCell[HoldComplete[
    ratingData = Flatten[Table[{N[x], "S" <> ToString[s], "I" <> ToString[j],
      2. + .4 x + .7 Sin[s] + .5 Cos[j] + .1 Sin[x + s + j]},
      {s, 1, 4}, {j, 1, 4}, {x, 0, 3}], 2];
    crossed = MarcoThiel`MMAMixedEffects`MixedEffectsModelFit[
      ratingData, {1, x}, {{{1}, subject}, {{1}, item}},
      {x, subject, item}];
    crossed["Converged"]
  ]],
  outputCell[True],
  Cell["Generalized and nonlinear models", "Subsection"],
  Cell["Use an explicit response family for events or counts:", "Text"],
  inputCell[HoldComplete[
    eventData = Flatten[Table[{N[k], "P" <> ToString[g],
      Boole[Mod[3 k + g, 7] < Round[7./(1. + Exp[1.1 - .55 k - .12 g])]]},
      {g, 1, 6}, {k, 0, 4}], 1];
    eventFit = MarcoThiel`MMAMixedEffects`GeneralizedMixedEffectsModelFit[
      eventData, {1, treatment}, {{1}, patient},
      {treatment, patient}, ExponentialFamily -> "Binomial"];
    eventFit["Converged"]
  ]],
  outputCell[True],
  Cell["Or give a symbolic nonlinear mean expression and starting values:", "Text"],
  inputCell[HoldComplete[
    growthData = Flatten[Table[{N[a], "T" <> ToString[g],
      (190. + 6. g)/(1. + Exp[(700. - a)/350.]) + 2. Cos[g + .003 a]},
      {g, 1, 4}, {a, {118., 484., 664., 1004., 1231., 1372., 1582.}}], 1];
    growthFit = MarcoThiel`MMAMixedEffects`NonlinearMixedEffectsModelFit[
      growthData, asym/(1 + Exp[(xmid - age)/scal]),
      {asym -> 200., xmid -> 725., scal -> 350.},
      {{asym}, tree}, {age, tree}];
    growthFit["Converged"]
  ]],
  outputCell[True],
  Cell["Small-sample inference", "Subsection"],
  Cell["Satterthwaite degrees of freedom for the repeated-measures model:", "Text"],
  inputCell[HoldComplete[
    patientData = Flatten[Table[Table[{N[t], "P" <> ToString[i],
      10. + .35 t + 1.2 Sin[i] + .15 Cos[t + i]}, {t, 0, 4}],
      {i, 1, 8}], 1];
    satFit = MarcoThiel`MMAMixedEffects`MixedEffectsModelFit[
      patientData, {1, time}, {{1}, patient}, {time, patient},
      Method -> "REML", DegreesOfFreedomMethod -> "Satterthwaite"];
    KeyTake[SelectFirst[satFit["ParameterTableEntries"],
      #Parameter === "time" &],
      {"Estimate", "StandardError", "DegreesOfFreedom", "Statistic"}]
  ]],
  outputCell[<|"Estimate" -> .353, "StandardError" -> .0128,
    "DegreesOfFreedom" -> 31., "Statistic" -> 27.7|>],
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
  Sequence @@ MapIndexed[Cell[#1, "Item", CellID -> 730000 + First[#2]] &, {
    "mixed effects", "multilevel models", "hierarchical models",
    "repeated measures", "longitudinal data", "GLMM",
    "nonlinear mixed models", "REML", "Laplace approximation",
    "adaptive Gauss-Hermite quadrature", "Satterthwaite", "Kenward-Roger"}]
}];
notebook = replaceGroup[notebook, "CompatibilityWolframLanguageVersionRequired", {
  Cell["13.0+", "Text"]
}];
notebook = replaceGroup[notebook, "Disclosures", {
  Cell["No network service, API, Wolfram Cloud account, parallel kernel, subkernel, or GPU is used while fitting models.", "Item"],
  Cell["Optional validation scripts invoke local R or Python installations only when run explicitly by the user.", "Item"],
  Cell["Documentation examples generate their data deterministically and read no files. The optional validation scripts in the source repository read the benchmark data files stored there.", "Item"],
  Cell["ProgressReporting may create a temporary notebook progress panel; it does not persistently modify the front end.", "Item"]
}];
notebook = replaceGroup[notebook, "Author Notes", {
  Cell["The clinical character Maya and all patient measurements in the Community article are original fictional and synthetic material created for this project. Public benchmark datasets are attributed in THIRD_PARTY_DATA.md with their upstream package versions and licences.", "Text"]
}];

(* These sections are optional.  Remove the converter's instructional cells
   instead of publishing them as literal resource content. *)
notebook = replaceGroup[notebook, "Related Resource Objects", {}];
notebook = replaceGroup[notebook, "Source/Reference Citation", {}];
notebook = replaceGroup[notebook, "Links", {}];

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

(* An example Input cell containing TagBox[..., HoldForm] echoes itself back
   unevaluated on the published page instead of running; refuse to emit one. *)
heldInputCells = Cases[notebook,
  Cell[BoxData[b_], "Input", ___] /; !FreeQ[b, TagBox[_, HoldForm]],
  Infinity];
If[heldInputCells =!= {},
  Print["ERROR: ", Length[heldInputCells],
    " example Input cell(s) are HoldForm-wrapped and would not evaluate."];
  Exit[5]];

remainingDefaultCells = Cases[notebook,
  cell_Cell /; MemberQ[
    Flatten[Cases[cell, HoldPattern[CellTags -> tags_] :> Flatten[{tags}],
      Infinity]], "DefaultContent"], Infinity];

Put[notebook, definition];
Print["Populated Resource Definition Notebook: ", definition];
Print["Paclet directory: ", candidateRoot];
Print["Remaining default-content cells: ", Length[remainingDefaultCells]];
If[remainingDefaultCells =!= {},
  Print["ERROR: converter placeholder content survived population; a ",
    "TemplateGroupName in this script no longer matches the notebook."];
  Exit[6]];
Exit[0];

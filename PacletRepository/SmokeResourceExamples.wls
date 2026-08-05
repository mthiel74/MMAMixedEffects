(* Evaluate every example Input cell of a populated Resource Definition
   Notebook against a candidate paclet, exactly as a visitor to the
   repository page would.  Fails on unparseable boxes, HoldForm-wrapped
   cells (the inert-example bug), any generated message, or $Failed.

   Usage:
     wolframscript -file SmokeResourceExamples.wls \
       /path/to/ResourceDefinition.nb /path/to/candidate-paclet-root *)

If[Length[$ScriptCommandLine] < 3,
  Print["Usage: wolframscript -file SmokeResourceExamples.wls ",
    "/path/to/ResourceDefinition.nb /path/to/candidate-paclet-root"];
  Exit[2]];

definition = ExpandFileName[$ScriptCommandLine[[-2]]];
pacletRoot = ExpandFileName[Last[$ScriptCommandLine]];
If[!FileExistsQ[definition] || !DirectoryQ[pacletRoot],
  Print["Missing definition notebook or paclet root."]; Exit[3]];

PacletDirectoryLoad[pacletRoot];
loadOK = Quiet[Check[Needs["MarcoThiel`MMAMixedEffects`"]; True, False]];
If[!loadOK,
  Print["FAIL: Needs[\"MarcoThiel`MMAMixedEffects`\"] failed against ",
    pacletRoot]; Exit[4]];

notebook = Quiet[Check[Get[definition], $Failed]];
If[Head[notebook] =!= Notebook,
  Print["FAIL: could not read ", definition]; Exit[3]];

groupName[Cell[CellGroupData[{header_Cell, ___}, ___], ___]] :=
  FirstCase[header,
    HoldPattern["TemplateGroupName" -> name_] :> name,
    Missing["NotFound"], Infinity];
groupName[_] := Missing["NotFound"];

exampleGroup = FirstCase[notebook,
  group_Cell /; groupName[group] === "ExampleNotebook" :> group,
  Missing["NotFound"], Infinity];
If[Head[exampleGroup] =!= Cell,
  Print["FAIL: no ExampleNotebook group found in ", definition]; Exit[5]];

(* Document-order Input and Output cells; an Output immediately following an
   Input is treated as that cell's stored (display-rounded) expected value. *)
ioCells = Cases[exampleGroup,
  Cell[BoxData[boxes_], style : ("Input" | "Output"), ___] :> {style, boxes},
  Infinity];
inputCells = Flatten[Reap[Do[
  If[ioCells[[k, 1]] === "Input",
    Sow[{ioCells[[k, 2]],
      If[k < Length[ioCells] && ioCells[[k + 1, 1]] === "Output",
        ioCells[[k + 1, 2]], None]}]],
  {k, Length[ioCells]}]][[2]], 1];
If[inputCells === {},
  Print["FAIL: ExampleNotebook group contains no Input cells"]; Exit[5]];

(* A stored output is display-rounded, so numeric agreement is judged at the
   precision the stored number actually shows (half a unit in its last
   printed decimal, plus 2% slack for the boundary). *)
decimalsShown[x_] := Module[{s = ToString[InputForm[x]], pos},
  pos = StringPosition[s, "."];
  If[pos === {} || StringContainsQ[s, "*^"], 6,
    StringLength[StringDrop[s, pos[[1, 1]]]]]];
compatibleQ[expected_?NumericQ, actual_?NumericQ] :=
  Abs[N[expected] - N[actual]] <= .51*10.^(-decimalsShown[expected]);
compatibleQ[expected_Association, actual_Association] :=
  Length[expected] === Length[actual] &&
    And @@ MapThread[compatibleQ, {Keys[expected], Keys[actual]}] &&
    And @@ MapThread[compatibleQ, {Values[expected], Values[actual]}];
compatibleQ[expected_, actual_] /; !AtomQ[expected] && !AtomQ[actual] :=
  Head[expected] === Head[actual] &&
    Length[expected] === Length[actual] &&
    And @@ MapThread[compatibleQ,
      {List @@ expected, List @@ actual}];
compatibleQ[expected_, actual_] := expected === actual;

failures = 0;
Do[
  Module[{boxes = inputCells[[k, 1]], storedBoxes = inputCells[[k, 2]],
      held, hadMessage = False, result, expected},
    held = Quiet[Check[
      ToExpression[boxes, StandardForm, HoldComplete], $Failed]];
    Which[
      held === $Failed,
        Print["cell ", k, ": FAIL (unparseable boxes)"]; failures++,
      !FreeQ[held, HoldForm],
        Print["cell ", k, ": FAIL (HoldForm-wrapped, evaluates inert)"];
        failures++,
      True,
        result = Check[ReleaseHold[held], hadMessage = True; $Failed];
        Which[
          hadMessage || !FreeQ[{result}, $Failed] ||
            !FreeQ[{result},
              _MarcoThiel`MMAMixedEffects`MixedEffectsModelFit |
              _MarcoThiel`MMAMixedEffects`GeneralizedMixedEffectsModelFit |
              _MarcoThiel`MMAMixedEffects`NonlinearMixedEffectsModelFit],
          Print["cell ", k, ": FAIL (messages, $Failed, or unevaluated ",
            "fit call): ", Short[result, 2]]; failures++,
          storedBoxes =!= None &&
            !TrueQ[compatibleQ[
              expected = ToExpression[storedBoxes, StandardForm], result]],
          Print["cell ", k, ": FAIL (stored Output cell disagrees with ",
            "evaluated result at its displayed precision): stored ",
            InputForm[expected], " vs actual ", InputForm[result]];
          failures++,
          True,
          Print["cell ", k, ": ok",
            If[storedBoxes =!= None, " (matches stored output)", ""]]]]],
  {k, Length[inputCells]}];

If[failures > 0,
  Print["RESOURCE EXAMPLES SMOKE: FAIL (", failures, " of ",
    Length[inputCells], " cells)"]; Exit[1],
  Print["RESOURCE EXAMPLES SMOKE: PASS (", Length[inputCells],
    " cells evaluated)"]; Exit[0]];

(* Re-evaluate the examples of every reference page the way a reader would.

   For each page a fresh context is used; the Examples Initialization cells
   and then every Input cell are evaluated in order from their stored boxes.
   The check fails when an input cannot be parsed, issues a message where the
   page shows none (or issues none where the page shows one), returns a
   failure that the page does not show, leaves a fitting call unevaluated,
   returns an unconverged fit, or gives numbers that differ from the stored
   Output cell.

   Usage: wolframscript -file Documentation/CheckDocumentationExamples.wls [verbose] [paclet root] *)

(* An optional argument names another paclet root to check, such as the
   publisher-qualified repository candidate. *)
packageRoot = SelectFirst[Rest[$ScriptCommandLine],
  DirectoryQ[#] && FileExistsQ[FileNameJoin[{#, "PacletInfo.wl"}]] &,
  DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]]];
documentationRoot = FileNameJoin[{packageRoot, "Documentation"}];
symbolDirectory = FileNameJoin[{documentationRoot, "English", "ReferencePages", "Symbols"}];
verbose = MemberQ[$ScriptCommandLine, "verbose"];
(* The same check runs against the publisher-qualified repository candidate,
   whose public context is MarcoThiel`MMAMixedEffects`. *)
pacletName = Lookup[First[Get[FileNameJoin[{packageRoot, "PacletInfo.wl"}]]], "Name"];
publicContext = StringReplace[pacletName, "/" -> "`"] <> "`";
PacletDirectoryLoad[packageRoot]; Needs[publicContext];
modelHead = Symbol[publicContext <> "MixedEffectsModel"];
files = Sort[FileNames["*.nb", symbolDirectory]];
If[files === {}, Print["DOCUMENTATION EXAMPLES: no reference pages"]; Exit[2]];

reals[expression_] := Cases[expression, _Real, Infinity];
modelQ[expression_] := Head[expression] === modelHead;
fittingHeads = Alternatives @@ (Symbol[publicContext <> #] & /@ {"MixedEffectsModelFit",
  "GeneralizedMixedEffectsModelFit", "NonlinearMixedEffectsModelFit"});
SetAttributes[inPageContext, HoldRest];
inPageContext[context_String, body_] := Block[{$Context = context,
  $ContextPath = {context, publicContext, "System`"}}, body];

problems = {}; inputCount = 0; outputCount = 0; fitCount = 0; messageCount = 0;

checkPage[file_String, pageIndex_Integer] := Module[
  {notebook, context = "MMAMixedEffectsDocumentationCheck" <> ToString[pageIndex] <> "`",
   page = FileBaseName[file], cells, groups = {}, note},
  note[label_, kind_] := AppendTo[problems, {page, kind, label}];
  notebook = inPageContext[context, Get[file]];
  If[Head[notebook] =!= Notebook, note["", "invalid notebook"]; Return[Null]];
  cells = Cases[notebook, Cell[content_, style : "ExampleInitialization" | "Input" |
      "Output" | "Message", ___] :> {style, content}, Infinity];
  (* Attach to each input the Message and Output cells that follow it. *)
  Scan[Function[cell,
    If[MemberQ[{"ExampleInitialization", "Input"}, First[cell]],
      AppendTo[groups, <|"Style" -> First[cell], "Input" -> Last[cell],
        "Messages" -> {}, "Output" -> None|>],
      If[groups =!= {},
        If[First[cell] === "Message",
          groups[[-1, "Messages"]] = Append[groups[[-1, "Messages"]], Last[cell]],
          groups[[-1, "Output"]] = Last[cell]]]]], cells];
  Scan[Function[group, Module[
    {held, label, result, messages, stored, fresh, old, difference, expectMessage,
     storedFailure},
    held = inPageContext[context,
      Quiet[Check[ToExpression[group["Input"], StandardForm, HoldComplete], $Failed]]];
    label = StringTake[StringReplace[ToString[held, InputForm],
      {context -> "", Whitespace .. -> " "}], UpTo[90]];
    If[held === $Failed, note[label, "unparseable input"]; Return[Null, Module]];
    If[group["Style"] === "Input", inputCount++];
    (* Messages are not printed here but still recorded in $MessageList;
       Quiet would hide them from the list as well. *)
    Block[{$MessageList = {}, $Messages = {}},
      result = inPageContext[context, Replace[held, {
        HoldComplete[CompoundExpression[first__, Null]] :> CompoundExpression[first],
        HoldComplete[only_] :> only}]];
      messages = $MessageList];
    expectMessage = group["Messages"] =!= {};
    If[expectMessage, messageCount++];
    If[messages =!= {} && !expectMessage,
      note[label, "unexpected message " <> ToString[messages]]];
    If[messages === {} && expectMessage, note[label, "the page shows a message, none was issued"]];
    stored = If[group["Output"] === None, None, inPageContext[context,
      Quiet[Check[ToExpression[group["Output"], StandardForm, HoldComplete], $Failed]]]];
    storedFailure = stored =!= None && !FreeQ[stored, $Failed | _Failure];
    If[!FreeQ[result, $Failed | _Failure] && !expectMessage && !storedFailure,
      note[label, "failure value"]];
    If[!FreeQ[result /. _modelHead -> Null,
        fittingHeads[___]], note[label, "unevaluated fitting call"]];
    If[modelQ[result], fitCount++;
      If[!TrueQ[result["Converged"]], note[label, "fit did not converge"]]];
    If[stored =!= None, outputCount++;
      If[stored === $Failed, note[label, "stored output unparseable"],
        (* A fitted model is compared through its estimates, anything else
           through every machine number of its displayed form. *)
        If[modelQ[result] && MatchQ[stored, HoldComplete[_?modelQ]],
          fresh = Flatten[{Values[result["FixedEffects"]], result["LogLikelihood"]}];
          old = Flatten[{Values[First[stored]["FixedEffects"]],
            First[stored]["LogLikelihood"]}],
          fresh = reals[inPageContext[context, ToExpression[
            ToBoxes[result, StandardForm], StandardForm, HoldComplete]]];
          old = reals[stored]];
        difference = If[Length[fresh] =!= Length[old], Infinity,
          If[fresh === {}, 0., Max[Abs[fresh - old]/(1. + Abs[old])]]];
        If[Head[inPageContext[context, ToBoxes[result, StandardForm]]] =!=
            Head[group["Output"] /. BoxData[boxes_] :> boxes],
          note[label, "output form differs from the stored output"]];
        (* Results without machine numbers (strings, integers, True, names,
           failure values) must be reproduced exactly. *)
        If[fresh === {} && old === {} && !modelQ[result] && FreeQ[result, _Graphics] &&
            result =!= Block[{$Messages = {}}, inPageContext[context, ReleaseHold[stored]]],
          note[label, "result differs from the stored output"]];
        If[difference > 10.^-6,
          note[label, "numbers differ from the stored output (" <>
            ToString[difference] <> ")"]]]];
    If[verbose, Print[page, "  ", label]]]], groups];
  If[Count[groups, _?(#["Style"] === "Input" &)] < 5, note["", "fewer than five inputs"]];
  If[Count[groups, _?(#["Style"] === "ExampleInitialization" &)] < 1,
    note["", "no initialization cell"]];
];

MapIndexed[checkPage[#1, First[#2]] &, files];
Print[<|"Pages" -> Length[files], "InputCells" -> inputCount,
  "OutputCells" -> outputCount, "ShownMessages" -> messageCount,
  "FittedModelOutputs" -> fitCount, "Problems" -> Length[problems]|>];
Scan[Print["  ", #[[1]], ": ", #[[2]], "  |  ", #[[3]]] &, problems];
pass = problems === {} && inputCount >= 100;
Print[If[pass, "DOCUMENTATION EXAMPLES: PASS", "DOCUMENTATION EXAMPLES: FAIL"]];
Exit[If[pass, 0, 1]];

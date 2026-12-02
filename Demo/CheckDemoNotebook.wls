(* Re-evaluate the demonstration notebook the way a reader would.

   Every Input cell is evaluated in order in this fresh kernel.  The check
   fails if a cell cannot be parsed, emits a message, returns $Failed or a
   Failure, leaves a fitting call unevaluated, returns a fit that did not
   converge, or produces numbers that differ from the stored Output cell.

   Usage: wolframscript -file Demo/CheckDemoNotebook.wls [verbose] *)

demoDirectory = DirectoryName[ExpandFileName[$InputFileName]];
packageRoot = DirectoryName[demoDirectory];
path = FileNameJoin[{demoDirectory, "MMAMixedEffectsDemo.nb"}];
verbose = MemberQ[$ScriptCommandLine, "verbose"];
If[!FileExistsQ[path], Print["DEMO CHECK: missing notebook"]; Exit[2]];
(* The stored Output cells contain fitted-model expressions.  Load the package
   before reading the file so that their symbols resolve to the package
   context rather than being created in Global`. *)
PacletDirectoryLoad[packageRoot]; Needs["MMAMixedEffects`"];
notebook = Get[path];
If[Head[notebook] =!= Notebook, Print["DEMO CHECK: invalid notebook"]; Exit[3]];

expectedVersion = Lookup[First[Get[FileNameJoin[{packageRoot, "PacletInfo.wl"}]]],
  "Version"];
tagging = TaggingRules /. Options[notebook, TaggingRules];

(* Pair each Input cell with the Output cell that directly follows it. *)
flat = Cases[notebook, Cell[_, "Input" | "Output", ___], Infinity];
pairs = {};
Do[If[flat[[i, 2]] === "Input",
   AppendTo[pairs, {flat[[i, 1]],
     If[i < Length[flat] && flat[[i + 1, 2]] === "Output", flat[[i + 1, 1]], None]}]],
  {i, Length[flat]}];

reals[expression_] := Cases[expression, _Real, Infinity];
modelQ[expression_] := MatchQ[expression, _Symbol?(SymbolName[#] === "MixedEffectsModel" &)[_Association]];
problems = {}; fits = 0;
Do[Module[{held, result, messages, stored, fresh, old, label, difference},
   held = Quiet[Check[ToExpression[pairs[[i, 1]], StandardForm, HoldComplete], $Failed]];
   label = StringTake[StringReplace[ToString[held, InputForm], Whitespace .. -> " "], UpTo[100]];
   If[held === $Failed, AppendTo[problems, {i, "unparseable", label}]; Continue[]];
   (* A cell ending in a semicolon is evaluated without its trailing Null so
      that an assigned fit can still be inspected. *)
   Block[{$MessageList = {}},
     result = Replace[held, {HoldComplete[CompoundExpression[first_, Null]] :> first,
       HoldComplete[only_] :> only}];
     messages = $MessageList];
   If[messages =!= {}, AppendTo[problems, {i, "messages " <> ToString[messages], label}]];
   If[!FreeQ[result, $Failed | _Failure],
     AppendTo[problems, {i, "failure value", label}]];
   If[!FreeQ[result, _Symbol?(MemberQ[{"MixedEffectsModelFit",
          "GeneralizedMixedEffectsModelFit", "NonlinearMixedEffectsModelFit"},
          SymbolName[#]] &)[___]],
     AppendTo[problems, {i, "unevaluated fitting call", label}]];
   If[MatchQ[result, _Symbol?(SymbolName[#] === "MixedEffectsModel" &)[_Association]],
     fits++;
     If[!TrueQ[result["Converged"]], AppendTo[problems, {i, "fit did not converge", label}]]];
   (* Stored output: same count of machine numbers, agreeing to 1e-6 relative. *)
   If[pairs[[i, 2]] =!= None && FreeQ[held, AbsoluteTiming],
     stored = Quiet[Check[ToExpression[pairs[[i, 2]], StandardForm, HoldComplete], $Failed]];
     If[stored === $Failed,
       AppendTo[problems, {i, "stored output unparseable", label}],
       (* A fitted model is compared through its estimates; anything else
          through every machine number in its displayed form. *)
       If[modelQ[result] && MatchQ[stored, HoldComplete[_?modelQ]],
         fresh = Flatten[{Values[result["FixedEffects"]], result["LogLikelihood"]}];
         old = Flatten[{Values[First[stored]["FixedEffects"]], First[stored]["LogLikelihood"]}],
         fresh = reals[ToExpression[ToBoxes[result, StandardForm], StandardForm, HoldComplete]];
         old = reals[stored]];
       difference = If[Length[fresh] =!= Length[old], Infinity,
         If[fresh === {}, 0., Max[Abs[fresh - old]/(1. + Abs[old])]]];
       (* The displayed form must be of the same kind (a table stays a table). *)
       If[Head[ToBoxes[result, StandardForm]] =!= Head[pairs[[i, 2]] /. BoxData[b_] :> b],
         AppendTo[problems, {i, "output form differs from stored output", label}]];
       If[difference > 10.^-6, AppendTo[problems,
         {i, "differs from stored output (" <> ToString[difference] <> ")", label}]]]];
   If[verbose, Print[IntegerString[i, 10, 2], "  ", label];
     If[FreeQ[result, _Graphics | _Legended] && result =!= Null &&
         !MatchQ[result, _Symbol?(SymbolName[#] === "MixedEffectsModel" &)[_]],
       Print["      -> ", StringTake[StringReplace[ToString[result, InputForm],
         Whitespace .. -> " "], UpTo[330]]]]]],
  {i, Length[pairs]}];

report = <|"NotebookVersion" -> Lookup[tagging, "MMAMixedEffectsVersion", Missing[]],
  "PacletVersion" -> expectedVersion, "InputCells" -> Length[pairs],
  "OutputCells" -> Count[pairs[[All, 2]], Except[None]], "ConvergedFits" -> fits,
  "GraphicsBoxes" -> Count[notebook, _GraphicsBox, Infinity],
  "Problems" -> Length[problems], "Bytes" -> FileByteCount[path]|>;
Print[report];
Scan[Print["  cell ", #[[1]], ": ", #[[2]], "  |  ", #[[3]]] &, problems];
pass = problems === {} && report["NotebookVersion"] === expectedVersion &&
  Length[pairs] >= 30 && fits >= 8;
Print[If[pass, "DEMO NOTEBOOK: PASS", "DEMO NOTEBOOK: FAIL"]];
Exit[If[pass, 0, 1]];

(* Lightweight deterministic CSV I/O for validation runners.
   Direct WolframKernel CSV Import can initialize front-end import services on
   some installations; these small reference files need only RFC-style quoted
   fields without embedded newlines. ReadList keeps validation headless. *)

ClearAll[validationCSVUnquote, validationCSVFields, validationParseField,
  validationReadCSV, validationCSVQuote, validationWriteCSV,
  validationRowsAsAssociations, validationFileSHA256];

validationCSVUnquote[text_String] := Module[{trimmed = StringTrim[text]},
  If[StringLength[trimmed] >= 2 && StringStartsQ[trimmed, "\""] &&
      StringEndsQ[trimmed, "\""],
    StringReplace[StringTake[trimmed, {2, -2}], "\"\"" -> "\""],
    trimmed]
];

validationCSVFields[record_String] := Module[
  {characters = Characters[record], fields = {}, current = "", quoted = False,
   i = 1, character},
  While[i <= Length[characters],
    character = characters[[i]];
    Which[
      character === "\"" && quoted && i < Length[characters] &&
          characters[[i + 1]] === "\"",
        current = current <> "\""; i += 2,
      character === "\"",
        quoted = !quoted; i++,
      character === "," && !quoted,
        AppendTo[fields, current]; current = ""; i++,
      True,
        current = current <> character; i++
    ]
  ];
  Append[fields, current]
];

validationParseField[text_String] := Module[{clean = validationCSVUnquote[text]},
  Which[
    clean === "" || MemberQ[{"NA", "NaN", "null", "NULL"}, clean],
      Missing["NotAvailable"],
    StringMatchQ[clean,
      RegularExpression["[-+]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:(?:[eE]|\\*\\^)[-+]?[0-9]+)?"]],
      Quiet[Check[ToExpression[
        StringReplace[clean,
          RegularExpression["([eE])(?=[-+]?[0-9]+$)"] -> "*^"], InputForm],
        clean]],
    MemberQ[{"TRUE", "True", "true"}, clean], True,
    MemberQ[{"FALSE", "False", "false"}, clean], False,
    True, clean
  ]
];

validationReadCSV[file_String] := Module[{records},
  records = ReadList[file, Record, RecordSeparators -> {"\n"}];
  records = Select[records, StringLength[StringTrim[#]] > 0 &];
  validationParseField /@ validationCSVFields[#] & /@ records
];

validationCSVQuote[value_] := Module[{text},
  text = Which[
    MissingQ[value], "",
    TrueQ[value], "TRUE",
    value === False, "FALSE",
    NumericQ[value], ToString[N[value], InputForm],
    True, ToString[value, InputForm]
  ];
  If[StringQ[value], "\"" <> StringReplace[value, "\"" -> "\"\""] <> "\"", text]
];

validationWriteCSV[file_String, rows_List] := Module[{stream},
  stream = OpenWrite[file, CharacterEncoding -> "UTF-8"];
  If[stream === $Failed, Return[$Failed]];
  Scan[WriteString[stream, StringRiffle[validationCSVQuote /@ #, ","], "\n"] &, rows];
  Close[stream];
  file
];

validationRowsAsAssociations[rows_List] /; Length[rows] >= 1 :=
  AssociationThread[First[rows], #] & /@ Rest[rows];

validationFileSHA256[file_String] := IntegerString[FileHash[file, "SHA256"], 16, 64];

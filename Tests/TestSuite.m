(* :Title: TestSuite.m                                              		*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2026 Rolf Mertig
	Copyright (C) 1997-2026 Frederik Orellana
	Copyright (C) 2014-2026 Vladyslav Shtabovenko
*)

(* :Summary:  	Test Suite for FeynCalc via MUnit. Doesn't require Wolfram
				Worbench to run												*)

(* ------------------------------------------------------------------------ *)

<< MUnit`
$FeynCalcStartupMessages = False;

If[testType===3,
	If[	!ValueQ[$LoadAddOns],
		$LoadAddOns={"TARCER"},
		$LoadAddOns=Join[$LoadAddOns,{"TARCER"}]
	];
	WriteString["stdout","Tests for TARCER.\n"]
];

If[testType===4,
	$LoadPhi=True;
	WriteString["stdout","Tests for PHI.\n"]
];

<<FeynCalc`


LaunchKernels[2];


progressLogger[mtFile_String] :=
      Module[{done = 0, total = Missing[], idToFile = Missing[], current = "", lastLen = 0,
                      dir = FileBaseName[mtFile], base = VerbosePrintLogger[], show, afterOutput},
              show[] := Module[{str},
                      If[     MissingQ[total],
                              total = Total[Length /@ Select[ToExpression /@ Names["Tests`" <> dir <> "`*"], ListQ]]
                      ];
                      str = ToString[done] <> "/" <> ToString[Max[total, done]] <> " done" <>
                              If[current =!= "", ", running " <> current, ""];
                      WriteString[$Output, "\r" <> str <> StringRepeat[" ", Max[0, lastLen - StringLength[str]]]];
                      lastLen = StringLength[str]
              ];
              (* after the base logger printed failure details, the progress line starts afresh *)
              afterOutput[event_, tr_] := (WriteString[$Output, "\n"]; base[event][tr]; lastLen = 0; done++; show[]);
              Join[base, <|
                      "LogTestInfo"                   -> Function[{id, idx, sec},
                              If[     MissingQ[idToFile],
                                      idToFile = Association[Flatten[Function[f,
                                              Thread[StringCases[ReadString[f], RegularExpression["\"(fcst[^\"]+)\""] -> "$1"] -> FileBaseName[f]]] /@
                                              FileNames["*.test", DirectoryName[mtFile]]]]
                              ];
                              current = Lookup[idToFile, ToString[id], ToString[id]];
                              show[]],
                      "LogSuccess"                    -> Function[{tr}, done++; show[]],
                      "LogFailure"                    -> Function[{tr}, afterOutput["LogFailure", tr]],
                      "LogMessagesFailure"    -> Function[{tr}, afterOutput["LogMessagesFailure", tr]],
                      "LogError"                              -> Function[{tr}, afterOutput["LogError", tr]]
              |>]
      ];

testRunner[test_String]:=
	(time=AbsoluteTime[];
	If[!MUnit`TestRun[test,Loggers->{progressLogger[FileBaseName[test]]}],
		FCPrint[0,"\n ERROR! Some tests from ", test, " failed! Test run aborted!\n",UseWriteString->True];
		Exit[1],
		FCPrint[0,"\nTiming: ", N[AbsoluteTime[] - time, 4], " seconds",UseWriteString->True];
		FCPrint[0,"\n\n",UseWriteString->True]
	]);

FCPrint[0,"Starting FeynCalc Test Suite on Mathematica ", $VersionNumber, "\n", UseWriteString->True];

Which[
testType===1,
fcTestList = Select[(FileNames["*.mt", FileNameJoin[{ParentDirectory@$FeynCalcDirectory, "Tests", "*"}]]),
	(StringFreeQ[#, ___ ~~ "TARCER" ~~ ___] && StringFreeQ[#, ___ ~~ "PHI" ~~ ___])&],
testType===2,
fcTestList = Select[StringCases[
FileNames["*.mt",
FileNameJoin[{ParentDirectory@$FeynCalcDirectory, "Tests", "*"}],
Infinity], RegularExpression[".*IntegrationTests.*"]]//Flatten,  StringFreeQ[#, ___ ~~ "TARCER" ~~ ___] &],
(* TARCER *)
testType===3,
fcTestList =Select[(FileNames["*.mt", FileNameJoin[{ParentDirectory@$FeynCalcDirectory, "Tests", "*"}]]),
	!StringFreeQ[#, ___ ~~ "TARCER" ~~ ___] &],
(* PHI *)
testType===4,
fcTestList =Select[(FileNames["*.mt", FileNameJoin[{ParentDirectory@$FeynCalcDirectory, "Tests", "*"}]]),
	!StringFreeQ[#, ___ ~~ "PHI" ~~ ___] &],
True,
FCPrint[0,"Error! Uknown test type",UseWriteString->True];
Exit[]
];

If[	onlyTest=!="" && Head[onlyTest]===String,
	strList = StringSplit[ToString[onlyTest],"|"];
	str = RegularExpression[(".*" <> # <> ".*")]& /@ strList;
	fcTestList = StringCases[fcTestList,Alternatives@@str]//Flatten;
	FCPrint[0,"Only following tests will be checked: ", fcTestList,UseWriteString->True];
	FCPrint[0,"\n",UseWriteString->True]
];

If[	onlySubTest=!="" && Head[onlySubTest]===String,
	strList = StringSplit[ToString[onlySubTest],"|"];
	$OnlySubTest = RegularExpression[(".*" <> # <> ".*")]& /@ strList,
	$OnlySubTest=""
];

SetAttributes[test, HoldAllComplete];

testRunner/@fcTestList;
FCPrint[0,"\n",UseWriteString->True];
FCPrint[0,"Done!\n",UseWriteString->True];
Return[1]

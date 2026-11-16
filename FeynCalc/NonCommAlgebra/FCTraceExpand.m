(* ::Package:: *)

(* ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ *)

(* :Title: FCTraceExpand													*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2026 Rolf Mertig
	Copyright (C) 1997-2026 Frederik Orellana
	Copyright (C) 2014-2026 Vladyslav Shtabovenko
*)

(* :Summary:  Expands traces using linearity							    *)

(* ------------------------------------------------------------------------ *)

FCTraceExpand::usage =
"FCTraceExpand[exp] expands traces of Dirac and $SU(N)$ matrices using
linearity of the trace. The traces themselves are not evaluated.";

(* ------------------------------------------------------------------------ *)

Begin["`Package`"]
End[]

Begin["`FCTraceExpand`Private`"]

dotSimp::usage="";
propPres::usage="";

Options[FCTraceExpand] = {
	DiracGammaExpand				-> True,
	PauliSigmaExpand				-> True,
	DiracTrace						-> True,
	PauliTrace						-> True,
	DotSimplify						-> True,
	FCE								-> False,
	FCI								-> False,
	FCTraceFactor					-> True,
	FCVerbose						-> False,
	Momentum 						-> All,
	PreservePropagatorStructures	-> False,
	SUNTrace 						-> True
};

FCTraceExpand[expr_, OptionsPattern[]] :=
	Block[{	ex, moms,res, diracTraces,diracTraces2, sunTraces,sunTraces2,
			pauliTraces, pauliTraces2, time, optVerbose},

		moms 		= OptionValue[Momentum];
		dotSimp 	= OptionValue[DotSimplify];
		propPres	= OptionValue[PreservePropagatorStructures];

		If [OptionValue[FCVerbose]===False,
			optVerbose=$VeryVerbose,
			If[MatchQ[OptionValue[FCVerbose], _Integer],
				optVerbose=OptionValue[FCVerbose]
			];
		];

		If[ OptionValue[FCI],
			ex = expr,
			ex = FCI[expr]
		];
		(*TODO: Add fast mode*)
		FCPrint[1, "FCTraceExpand: Entering.", FCDoControl->optVerbose];
		FCPrint[3, "FCTraceExpand: Entering with", ex, FCDoControl->optVerbose];

		If[ FreeQ2[ex,{DiracTrace, PauliTrace, SUNTrace}],
			Return[ex]
		];

		If[	OptionValue[SUNTrace],
			time = AbsoluteTime[];
			FCPrint[1, "FCTraceExpand: Expanding SU(N) traces.", FCDoControl->optVerbose];
			sunTraces = Cases2[ex, SUNTrace];
			sunTraces2 = sunTraces;

			FCPrint[3, "FCTraceExpand: Unique SU(N) traces:", sunTraces, FCDoControl->optVerbose];

			If[	OptionValue[FCTraceFactor],
				sunTraces2 = FCTraceFactor/@sunTraces2
			];

			If[ sunTraces =!= {},
				ex = ex /. Dispatch[Thread[sunTraces -> traceexpand[sunTraces2]]]
			];
			FCPrint[1, "FCTraceExpand: Done expanding SU(N) traces, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
		];

		If[	OptionValue[DiracTrace],
			time = AbsoluteTime[];
			FCPrint[1, "FCTraceExpand: Expanding Dirac traces.", FCDoControl->optVerbose];
			If [moms===All,
				diracTraces = Cases2[ex, DiracTrace],
				diracTraces = Select[Cases2[ex, DiracTrace], !FreeQ2[#, moms]&]
			];

			diracTraces2 = diracTraces;
			FCPrint[1, "FCTraceExpand: Unique Dirac traces: ", diracTraces2, FCDoControl->optVerbose];

			If [OptionValue[DiracGammaExpand],
				FCPrint[1, "FCTraceExpand: Applying DiracGammaExpand to the Dirac traces", FCDoControl->optVerbose];
				diracTraces2 = DiracGammaExpand[#,FCI->True]&/@diracTraces2;
				FCPrint[3, "FCTraceExpand: After applying DiracGammaExpand: ", diracTraces2,  FCDoControl->optVerbose]
			];

			If[	OptionValue[FCTraceFactor],
				FCPrint[1, "FCTraceExpand: Applying FCTraceFactor to the Dirac traces", FCDoControl->optVerbose];
				diracTraces2 = FCTraceFactor/@diracTraces2;
				FCPrint[3, "FCTraceExpand: After applying FCTraceFactor: ", diracTraces2,  FCDoControl->optVerbose]
			];

			If[ diracTraces =!= {},
				FCPrint[1, "FCTraceExpand: Applying traceexpand.", FCDoControl->optVerbose];
				ex = ex /. Dispatch[Thread[diracTraces -> traceexpand[diracTraces2]]];
				FCPrint[3, "FCTraceExpand: After applying traceexpand: ", ex,  FCDoControl->optVerbose]
			];

			FCPrint[1, "FCTraceExpand: Done expanding Dirac traces, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
		];


		If[	OptionValue[PauliTrace],
			time = AbsoluteTime[];
			FCPrint[1, "FCTraceExpand: Expanding Pauli traces.", FCDoControl->optVerbose];
			If [moms===All,
				pauliTraces = Cases2[ex, PauliTrace],
				pauliTraces = Select[Cases2[ex, PauliTrace], !FreeQ2[#, moms]&]
			];

			pauliTraces2 = pauliTraces;
			FCPrint[1, "FCTraceExpand: Done expanding Pauli traces: ", pauliTraces2, FCDoControl->optVerbose];

			If [OptionValue[PauliSigmaExpand],
				FCPrint[1, "FCTraceExpand: Applying PauliSigmaExpand to the Pauli traces", FCDoControl->optVerbose];
				pauliTraces2 = PauliSigmaExpand[#,FCI->True]&/@pauliTraces2;
				FCPrint[3, "FCTraceExpand: After applying PauliSigmaExpand ", pauliTraces2,  FCDoControl->optVerbose]
			];

			If[	OptionValue[FCTraceFactor],
				FCPrint[1, "FCTraceExpand: Applying FCTraceFactor to the Pauli traces", FCDoControl->optVerbose];
				pauliTraces2 = FCTraceFactor/@pauliTraces2;
				FCPrint[3, "FCTraceExpand: After applying FCTraceFactor: ", pauliTraces2,  FCDoControl->optVerbose]
			];

			If[ pauliTraces =!= {},
				FCPrint[1, "FCTraceExpand: Applying traceexpand.", FCDoControl->optVerbose];
				ex = ex /. Dispatch[Thread[pauliTraces -> traceexpand[pauliTraces2]]];
				FCPrint[3, "FCTraceExpand: After applying traceexpand: ", ex,  FCDoControl->optVerbose]
			];

			FCPrint[1, "FCTraceExpand: Done expanding Pauli traces, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
		];

		FCPrint[3, "FCTraceExpand: Intermediate result ", ex,  FCDoControl->optVerbose];

		If[	OptionValue[FCTraceFactor],
			FCPrint[1, "FCTraceExpand: Applying FCTraceFactor ", FCDoControl->optVerbose];
			ex = FCTraceFactor[ex];
			FCPrint[3, "FCTraceExpand: After applying FCTraceFactor ", ex,  FCDoControl->optVerbose]
		];

		res = ex;

		If[	OptionValue[FCE],
			res = FCE[res]
		];

		FCPrint[1, "FCTraceExpand: Leaving.", FCDoControl->optVerbose];

		FCPrint[3, "FCTraceExpand: Leaving with ", res,  FCDoControl->optVerbose];

		res
	];

traceexpand[x_] :=
	x /. {DiracTrace->expandDirac, PauliTrace->expandPauli, SUNTrace->expandColor};

expandDirac[x_] :=
	If [dotSimp,
		Distribute[DiracTrace@(Expand[DotSimplify[x,PreservePropagatorStructures->propPres,FCI->True]])],
		Distribute[DiracTrace@(Expand[x])]
	];

expandPauli[x_] :=
	If [dotSimp,
		Distribute[PauliTrace@(Expand[DotSimplify[x,PreservePropagatorStructures->propPres,FCI->True]])],
		Distribute[PauliTrace@(Expand[x])]
	];

expandColor[x_, OptionsPattern[]] :=
	If [dotSimp,
		Distribute[SUNTrace@(Expand2[DotSimplify[x,PreservePropagatorStructures->propPres,FCI->True],{SUNIndex,SUNFIndex}])],
		Distribute[SUNTrace@(Expand2[x,{SUNIndex,SUNFIndex}])]
	];

FCPrint[1,"FCTraceExpand.m loaded."];
End[]

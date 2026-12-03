(* ::Package:: *)

(* ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ *)

(* :Title: FCValuesSynchronizedQ											*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2026 Rolf Mertig
	Copyright (C) 1997-2026 Frederik Orellana
	Copyright (C) 2014-2026 Vladyslav Shtabovenko
*)

(*	:Summary:	Compares definitions of scalar products between kernels

				Supports parallel evaluation [X]
*)

(* ------------------------------------------------------------------------ *)

FCValuesSynchronizedQ::usage =
"FCValuesSynchronizedQ[{val1, val2}, type] compares  definitions of val1, val2,
...
between the master kernel and the subkernels and returns True if all of them
identical. Supported types are DownValues, UpValues and OwnValues.

This routine is only relevant in the parallel mode of FeynCalc. It helps to
avoid inconsistencies through definitions that were introduced before
activating the parallel mode and not correctly propagated to the subkernels";

FCValuesSynchronizedQ::nokernels =
"FeynCalc is currently not in the parallel mode, so no checks are being done.";

(* ------------------------------------------------------------------------ *)

Begin["`Package`"]
End[]

Begin["`FCValuesSynchronizedQ`Private`"]

Options[FCValuesSynchronizedQ] = {
	FCVerbose->False
};


(*	For OwnValues the symbols are passed by their full names, so that they are not evaluated	*)
compareValues[head_String,vtype_,spsVerbose_]:=
	Block[{currentKernel,parallelKernels},
	currentKernel = ToExpression[head, InputForm, vtype];
		parallelKernels = With[{xxx=head,yyy=vtype},ParallelEvaluate[ToExpression[xxx, InputForm, yyy], DistributedContexts -> None]];
		compareKernels[head, currentKernel, parallelKernels, spsVerbose]
	];

compareValues[head_,vtype_,spsVerbose_]:=
	Block[{currentKernel,parallelKernels},
	currentKernel = vtype[head];
		parallelKernels = With[{xxx=head,yyy=vtype},ParallelEvaluate[yyy[xxx], DistributedContexts -> None]];
		compareKernels[head, currentKernel, parallelKernels, spsVerbose]
	];

compareKernels[head_, currentKernel_, parallelKernels_, spsVerbose_]:=
	Block[{},
		Table[
		If[	Length[currentKernel]=!=Length[parallelKernels[[i]]],
			FCPrint[1,"FCValuesSynchronizedQ: Length mismatch between downvalues for "<>ToString[head]<>" on the master kernel and a subkernel: ",
				Length[currentKernel]," vs ",Length[parallelKernels[[i]]], FCDoControl->spsVerbose];
			Throw[False]
		];
		If[	currentKernel=!=parallelKernels[[i]],
			FCPrint[1,"FCValuesSynchronizedQ: Value mismatch between downvalues for "<>ToString[head]<>" on the master kernel and a subkernel.", FCDoControl->spsVerbose];
			Throw[False]
		];,{i,1,$KernelCount}];
		True
	];

(*	The first argument is held, so that OwnValues of symbols that have a value can be compared.
	For DownValues and UpValues it is evaluated as usual.	*)
SetAttributes[FCValuesSynchronizedQ, HoldFirst];

FCValuesSynchronizedQ[s_, vtype:(DownValues|UpValues), opts:OptionsPattern[]] :=
	valuesSynchronizedQ[Flatten[{s}], vtype, opts];

FCValuesSynchronizedQ[s_, OwnValues, opts:OptionsPattern[]] :=
	valuesSynchronizedQ[symbolNames[s], OwnValues, opts];

SetAttributes[symbolNames, HoldAll];
SetAttributes[symbolName, HoldAll];

symbolNames[s_List] :=
	Map[Function[x, symbolName[x], HoldAll], Unevaluated[s]];

symbolNames[s_] :=
	{symbolName[s]};

symbolName[x_Symbol] :=
	Context[x] <> SymbolName[Unevaluated[x]];

symbolName[x_] :=
	x;

valuesSynchronizedQ[symbols_List, vtype_, opts:OptionsPattern[]] :=
	Block[{currentKernel,parallelKernels, res, spsVerbose, lensPK},

		If[	OptionValue[FCValuesSynchronizedQ,{opts},FCVerbose]===False,
				spsVerbose=$VeryVerbose,
				If[MatchQ[OptionValue[FCValuesSynchronizedQ,{opts},FCVerbose], _Integer],
					spsVerbose=OptionValue[FCValuesSynchronizedQ,{opts},FCVerbose]
				];
		];

		FCPrint[1,"FCValuesSynchronizedQ: Comparing " <> ToString[vtype] <> " for the given symbols", FCDoControl->spsVerbose];

		If[	$ParallelizeFeynCalc,
			res = Catch[
				Join[Map[compareValues[#,vtype,spsVerbose]&,symbols]
			]],

			Message[FCValuesSynchronizedQ::nokernels];
			Return[True]
		];

		If[	MatchQ[res,{True...}],
				res=True,
				res=False
		];

		res
	];



FCPrint[1,"FCValuesSynchronizedQ.m loaded"];
End[]



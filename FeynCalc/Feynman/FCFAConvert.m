(* ::Package:: *)

(* ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ *)

(* :Title: FCFAConvert														*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2026 Rolf Mertig
	Copyright (C) 1997-2026 Frederik Orellana
	Copyright (C) 2014-2026 Vladyslav Shtabovenko
*)

(* :Summary:  FCFAConvert converts a FeynArts amplitude to FeynCalc			*)

(* ------------------------------------------------------------------------ *)

FCFAConvert::usage =
"FCFAConvert[exp] converts a FeynArts amplitude to FeynCalc.

For examples on using FCFAConvert please examine the example calculations
shipped with FeynCalc.";

IncomingMomenta::usage =
"IncomingMomenta is an option of FCFAConvert. It specifies how the incoming
momenta in the diagram should be named. The number and order of momenta in the
list of momenta should exactly match those in InsertFields of FeynArts.";

OutgoingMomenta::usage =
"OutgoingMomenta is an option of FCFAConvert. It specifies how the outgoing
momenta in the diagram should be named. The number and order of momenta in the
list of momenta should exactly match those in InsertFields of FeynArts.";

LoopMomenta::usage =
"LoopMomenta is an option of FCFAConvert. It specifies how the loop momenta in
the diagram should be named. The number and order of momenta in the list of
momenta should exactly match those in InsertFields of FeynArts.";

TransversePolarizationVectors::usage =
"TransversePolarizationVectors is an option of FCFAConvert. It specifies which
polarization vectors should be defined as transverse. A particle is specified
by its 4-momentum.";

DropSumOver::usage =
"DropSumOver is an option of FCFAConvert. When set to True, SumOver symbols in
the FeynArts diagrams will be dropped. Those symbols are usually not needed in
FeynCalc where Einstein summation always applies, but they might be kept for
other purposes.";

DropIndexSum::usage =
"DropIndexSum is an option of FCFAConvert and FCPrepareFAAmp. When set to True,
IndexSum symbols in the FeynArts diagrams will be dropped. This option is set
to True by default.";

FCFAConvert::sumOverWarn =
"You are omitting SumOver objects that may represent a nontrivial summation. \
This may lead to a loss of overall factors multiplying some of your diagrams. \
Please make sure that this is really what you want.";

FCFAConvert::sumOverMixedWarn =
"You are omitting SumOver objects whose summation index is present only in some \
of the terms of a diagram. In the terms without this index the summation \
produces a nontrivial factor (e.g. the number of colors) that will be lost, \
while in the other terms the index is summed over implicitly. Replacing such \
SumOver objects by the index range is also incorrect. Such diagrams usually \
originate from four-fermion vertices with several color structures. Please \
treat these SumOver objects term by term.";

FCFAConvert::indexSumWarn =
"The diagrams contain some explicit summations denoted with IndexSum that \
might become obscured during the convertion. The removal of IndexSum symbols \
can be disabled by setting the option DropIndexSum to False.";

FCFAConvert::noSpinors =
"Error! You are using a model that contains 4-fermion vertices, but the \
spinors were removed when calling CreateFeynAmp. Without spinors the function cannot \
reconstruct the correct relative signs in the amplitude. Please rerun CreateFeynAmp with \
the option Truncated set to False.";

(* ------------------------------------------------------------------------ *)

Begin["`Package`"]
End[]


Begin["`FCFAConvert`Private`"]

Options[FCFAConvert] = {
	ChangeDimension 				-> False,
	Contract 						-> False,
	DropSumOver 					-> False,
	DropIndexSum					-> True,
	FCFADiracChainJoin				-> True,
	FeynAmpDenominatorCombine		-> True,
	FinalSubstitutions				-> {},
	IncomingMomenta					-> {},
	InitialSubstitutions			-> {},
	List 							-> True,
	LoopMomenta						-> {},
	LorentzIndexNames				-> {},
	OutgoingMomenta					-> {},
	Prefactor 						-> 1,
	SMP 							-> False,
	SUNFIndexNames					-> {},
	SUNIndexNames					-> {},
	TransversePolarizationVectors	-> {},
	UndoChiralSplittings 			-> False
	};

FCFAConvert[(FeynArts`FAFeynAmpList)[infos__][diags___], OptionsPattern[]] :=
	Block[ {	diagsConverted,repRuleMomenta,repRuleLorentzIndices,
				repRulePolVectors,inMoms,outMoms,liNames,polVecs,loopMoms,dim,
				sunNames, sunfNames, repRuleSUNIndices, repRuleSUNFIndices,
				prefactor, inFAMoms, outFAMoms, loopFAMoms, lorentzIndices,
				sunIndices, sunfIndices, check, optDropSumOver},

		inMoms			= OptionValue[IncomingMomenta];
		outMoms			= OptionValue[OutgoingMomenta];
		loopMoms		= OptionValue[LoopMomenta];
		liNames			= OptionValue[LorentzIndexNames];
		sunNames		= OptionValue[SUNIndexNames];
		sunfNames		= OptionValue[SUNFIndexNames];
		polVecs			= OptionValue[TransversePolarizationVectors];
		dim				= OptionValue[ChangeDimension];
		prefactor		= OptionValue[Prefactor];
		optDropSumOver	= OptionValue[DropSumOver];

		repRuleMomenta = {};
		repRuleLorentzIndices={};
		repRuleSUNIndices={};
		repRuleSUNFIndices={};
		repRulePolVectors={};

		diagsConverted= Map[#[[3]]&,{diags}];

		loopFAMoms = Cases[{diags},System`Integral[lm__] :> {lm}, Infinity]//Flatten//Union;
		{inFAMoms,outFAMoms} = FeynArts`Process /. {infos} /. Rule[a_List,b_List]:>
			{
			If[a=!={},Transpose[a][[2]],{}],If[b=!={},Transpose[b][[2]],{}]
			};


		If[	OptionValue[DropIndexSum],
			If[	!FreeQ[diagsConverted,FeynArts`IndexSum],
				Message[FCFAConvert::indexSumWarn]
			]
		];

		diagsConverted = FCPrepareFAAmp[diagsConverted,UndoChiralSplittings->OptionValue[UndoChiralSplittings],SMP->OptionValue[SMP],
			FeynAmpDenominatorCombine->OptionValue[FeynAmpDenominatorCombine], DropIndexSum->OptionValue[DropIndexSum]];


		If[	OptionValue[InitialSubstitutions]=!={},
			diagsConverted = diagsConverted //. OptionValue[InitialSubstitutions]
		];

		diagsConverted = prefactor diagsConverted;

		(*
			If SumOver contains an index that is not present in the diagram (e.g. SUNFIndex),
			then it generates a nontrivial overall prefactor (e.g. SUNN) so that one may not
			naively discard SumOver in such diagrams! An example would be a quark triangle loop,
			where all external particles are not colored. Since the SM Model of FeynArts doesn't
			contain color deltas for quark-boson vertices (except for QCD vertices), it is important
			to warn the	user who wants to remove SumOver in such diagrams.
		 *)
		If[	optDropSumOver=!=False,
			If[	!FreeQ[diagsConverted,FeynArts`SumOver],
				(*	For each diagram: {some index is absent, some index is present only in some of the terms}	*)
				check = Map[sumOverCheck[#,optDropSumOver]&,diagsConverted];

				If[	MemberQ[check,{True,_}],
					Message[FCFAConvert::sumOverWarn];
					FCPrint[0, "FCFAConvert: Affected diagrams: ", Position[check,{True,_},{1}]]
				];

				If[	MemberQ[check,{_,True}],
					Message[FCFAConvert::sumOverMixedWarn];
					FCPrint[0, "FCFAConvert: Affected diagrams: ", Position[check,{_,True},{1}]]
				]
			];
			If[	optDropSumOver===True,
				diagsConverted = diagsConverted/.FeynArts`SumOver[___]:> 1,
				diagsConverted = diagsConverted/.FeynArts`SumOver[head_[__],__]/; MemberQ[optDropSumOver,head]:> 1
			]
		];



		lorentzIndices	= Cases[diagsConverted, LorentzIndex[in_,___] :> in]//Union;
		sunIndices 		= Cases[diagsConverted, SUNIndex[in_,___] :> in]//Union;
		sunfIndices 	= Cases[diagsConverted, SUNFIndex[in_,___] :> in]//Union;


		Switch[inMoms,
			_List,
			repRuleMomenta = MapIndexed[Rule[ToExpression["InMom"<>ToString[First[#2]]],#1]&,inMoms],
			_Symbol,
			repRuleMomenta = Table[Rule[ToExpression["InMom"<>ToString[i]],ToExpression[ToString[inMoms]<>ToString[i]]],{i,1,Length[inFAMoms]}],
			_,
			Null
		];

		Switch[outMoms,
			_List,
			repRuleMomenta =  Join[repRuleMomenta,MapIndexed[Rule[ToExpression["OutMom"<>ToString[First[#2]]],#1]&,outMoms]],
			_Symbol,
			repRuleMomenta = Join[repRuleMomenta,Table[Rule[ToExpression["OutMom"<>ToString[i]],ToExpression[ToString[outMoms]<>ToString[i]]],{i,1,Length[outFAMoms]}]],
			_,
			Null
		];

		Switch[loopMoms,
			_List,
			repRuleMomenta =  Join[repRuleMomenta,MapIndexed[Rule[ToExpression["LoopMom"<>ToString[First[#2]]],#1]&,loopMoms]],
			_Symbol,
			repRuleMomenta = Join[repRuleMomenta,Table[Rule[ToExpression["LoopMom"<>ToString[i]],ToExpression[ToString[loopMoms]<>ToString[i]]],{i,1,Length[loopFAMoms]}]],
			_,
			Null
		];

		Switch[liNames,
			_List,
			repRuleLorentzIndices = MapIndexed[Rule[ToExpression["Lor"<>ToString[First[#2]]],#1]&,liNames],
			_Symbol,
			repRuleLorentzIndices = Table[Rule[ToExpression["Lor"<>ToString[i]],ToExpression[ToString[liNames]<>ToString[i]]],{i,1,Length[lorentzIndices]}],
			_,
			Null
		];

		Switch[sunNames,
			_List,
			repRuleSUNIndices = MapIndexed[Rule[ToExpression["Glu"<>ToString[First[#2]]],#1]&,sunNames],
			_Symbol,
			repRuleSUNIndices = Table[Rule[ToExpression["Glu"<>ToString[i]],ToExpression[ToString[sunNames]<>ToString[i]]],{i,1,Length[sunIndices]}],
			_,
			Null
		];

		Switch[sunfNames,
			_List,
			repRuleSUNFIndices = MapIndexed[Rule[ToExpression["Col"<>ToString[First[#2]]],#1]&,sunfNames],
			_Symbol,
			repRuleSUNFIndices = Table[Rule[ToExpression["Col"<>ToString[i]],ToExpression[ToString[sunfNames]<>ToString[i]]],{i,1,Length[sunfIndices]}],
			_,
			Null
		];


		If[	polVecs=!={},
			repRulePolVectors = Map[Rule[Polarization[#,Pattern[x,BlankNullSequence[]]],
				Polarization[#,x,Transversality->True]]&,polVecs]
		];

		diagsConverted = diagsConverted /. Dispatch[repRuleMomenta] /. Dispatch[repRuleLorentzIndices] /. Dispatch[repRuleSUNIndices] /.
			Dispatch[repRuleSUNFIndices] /. repRulePolVectors;



		If[	OptionValue[ChangeDimension]=!=False,
			diagsConverted= ChangeDimension[diagsConverted,dim]
		];

		If[	TrueQ[OptionValue[Contract]],
			diagsConverted = Contract[#,FCI->True]&/@diagsConverted
		];

		If[	!OptionValue[List],
			diagsConverted = Total[diagsConverted]
		];

		If[	!FreeQ[diagsConverted,DiracIndex] && OptionValue[FCFADiracChainJoin],
			(*
			If[	FreeQ[diagsConverted, Spinor],
				Message[FCFAConvert::noSpinors]
			];
			*)
			diagsConverted = FCFADiracChainJoin[diagsConverted,FCI->True]
		];

		If[	OptionValue[FinalSubstitutions]=!={},
			diagsConverted = diagsConverted /. OptionValue[FinalSubstitutions]
		];

		Return[diagsConverted]

	];

(*
	Returns {some index is absent from the diagram, some index is present only in some of its terms}.
	Indices of external particles are present in all terms. An internal index is present in all terms
	if every sum containing it has it in all of its summands. Otherwise, we check it without expanding
	the diagram. Color indices are assumed not to appear in denominators.
*)
sumOverCheck[ex_, opt_] :=
	Block[{rest, inds, pres, intInds, sums},

		If[	Head[ex]===Times,
			rest = DeleteCases[ex, _FeynArts`SumOver],
			rest = ex
		];

		If[	!FreeQ[rest,FeynArts`SumOver],
			rest = ex /. _FeynArts`SumOver -> 1
		];

		If[	opt===True,
			inds = Cases[ex, FeynArts`SumOver[a_,__] :> a, Infinity]//Union,
			inds = Cases[ex, FeynArts`SumOver[a_,__]/; MemberQ[opt,Head[a]] :> a, Infinity]//Union
		];

		pres = Select[inds, !FreeQ[rest,#]&];
		intInds = Intersection[pres, Cases[ex, FeynArts`SumOver[a_,_] :> a, Infinity]];

		If[	intInds==={},
			sums = {},
			sums = Cases[rest, s_Plus /; !FreeQ[s,Alternatives@@intInds], {0,Infinity}]
		];

		{
			Length[pres] < Length[inds],
			AnyTrue[intInds, Function[ind,
				AnyTrue[sums, Function[sum, !FreeQ[sum,ind] && AnyTrue[List@@sum, FreeQ[#,ind]&]]] &&
				!indexPresentInEachTermQ[rest, ind]]]
		}
	];

(*	True if every term of the expanded expression ex contains ind. The expression is not expanded	*)
indexPresentInEachTermQ[ex_, ind_] :=
	Switch[Head[ex],
		Plus,
			AllTrue[List@@ex, indexPresentInEachTermQ[#,ind]&],
		Times | Dot | DOT | Power | DiracTrace | SUNTrace | PauliTrace,
			AnyTrue[List@@ex, indexPresentInEachTermQ[#,ind]&],
		_,
			!FreeQ[ex,ind]
	];

FCPrint[1,"FCFAConvert.m loaded."];
End[]

(* ::Package:: *)

(* ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ *)

(* :Title: FCLoopFindTopologies												*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2026 Rolf Mertig
	Copyright (C) 1997-2026 Frederik Orellana
	Copyright (C) 2014-2026 Vladyslav Shtabovenko
*)

(*	:Summary:	Extracts sets of propagtors for the topology
				identification

				Supports parallel evaluation [X]

*)

(* ------------------------------------------------------------------------ *)

FCLoopFindTopologies::usage =
"FCLoopFindTopologies[exp, {q1, q2, ...}] attempts to identify the loop
integral topologies present in exp by looking at the propagator denominators
that depend on the loop momenta q1, q2, ... . It returns a list of two
entries, where the first one is the original expression with the denominators
rewritten as GLIs, and the second one is the set of the identified topologies.

Each of the identified topologies must contain linearly independent
propagators (unless the option FCLoopBasisOverdeterminedQ is set to True), but
may lack propagators needed to form a complete basis.

Scaleless topologies are automatically removed, but this can be disabled by
setting the option FCLoopScalelessQ to True.";

ExtraPropagators::usage =
"ExtraPropagators is an option for FCLoopFindTopologies. It can be used to
specify extra propagators that do not explicitly appear in the input
expression but must be taken into account when constructing the sets of
propagators.";


FCLoopFindTopologies::failmsg = "Error! FCLoopFindTopologies has encountered a fatal problem and must abort the computation. \n
The problem reads: `1`";

Begin["`Package`"]
End[]

Begin["`FCLoopFindTopologies`Private`"];

Options[FCLoopFindTopologies] = {
	Collecting					 -> True,
	ExtraPropagators			 -> {},
	FCE							 -> False,
	FCI 						 -> False,
	FeynAmpDenominatorExplicit	 -> False,
	FCParallelize				 -> True,
	FCLoopBasisOverdeterminedQ	 -> True,
	FCLoopGetKinematicInvariants -> True,
	FCLoopIsolate				 -> True,
	FCLoopScalelessQ			 -> False,
	FCVerbose					 -> False,
	FDS							 -> True,
	Factoring					 -> False,
	FinalSubstitutions			 -> {},
	Head						 -> {Identity, FCGV["GLIProduct"]},
	IsolateFast					 -> False,
	IsolateNames				 -> False,
	MomentumCombine				 -> True,
	Names						 -> "fctopology",
	"NonstandardPropagators"	 -> False,
	Ordering					 -> {},
	PreferredTopologies			 -> {},
	SetDimensions				 -> {D}
};

sortingFu[x_, y_] :=
	If[	LeafCount[x] === LeafCount[y],
		x < y,
		LeafCount[x] < LeafCount[y]
	];


FCLoopFindTopologies[expr_, lmoms_List, OptionsPattern[]] :=
	Block[{	ex, optExtraPropagators, optCollecting, time, res, tmp, tmp2, loopDen, denList, denListEval, trp,
			topoHead, topoList, topoList2, ruleGLI, matchedSubtopologies, rulesMatchedSubtopologies,
			check, finalRule, optNames, overDetermined, newNames, oldNames, ruleNames, finalTopologies,
			extraPropagatorsFirst,extraPropagatorsLast, addF, addL, arrayF, arrayL, denFreePart, denPart,
			denFreeTopoName, topoTempName, optFactoring, namesPreferredTopologies, preferredTopologiesAbsent, optFDS, allFADs,
			allFADsSimp, ruleFADsSimp, exFinal, optOrdering, orderingFirst, orderingLast, topoName, optHead,
			momenta, optFinalSubstitutions, optFCLoopIsolate, scalelessTopologies ,ruleScalelessTopologies, emoms,
			spsFromDownValues, optSetDimensions, kinInvs, optFCParallelize, time0, optPreferredTopologies,
			finalTopologiesCheckRhs, finalTopologiesCheckLhs, relatedSubtopologies, rule, realTopologies,
			preferredTopologiesPresent, optVerbose, allToposToCheck},

		optExtraPropagators 	= OptionValue[ExtraPropagators];
		optOrdering 			= OptionValue[Ordering];
		optPreferredTopologies	= OptionValue[PreferredTopologies];
		optCollecting 			= OptionValue[Collecting];
		optHead					= OptionValue[Head];
		optFactoring 			= OptionValue[Factoring];
		optNames 				= OptionValue[Names];
		optFDS					= OptionValue[FDS];
		optFinalSubstitutions   = OptionValue[FinalSubstitutions];
		optFCLoopIsolate 		= OptionValue[FCLoopIsolate];
		optSetDimensions		= OptionValue[SetDimensions];
		optFCParallelize		= OptionValue[FCParallelize];

		optPreferredTopologies = optPreferredTopologies /. FCTopology[id_,re_]:> FCTopology[topoName[id],re];

		ruleScalelessTopologies = {};

		If[	OptionValue[FCVerbose]===False,
			optVerbose=$VeryVerbose,
			If[	MatchQ[OptionValue[FCVerbose], _Integer],
				optVerbose=OptionValue[FCVerbose]
			];
		];

		If [!FreeQ2[$ScalarProducts, lmoms],
			Message[FCLoopFindTopologies::failmsg, "The loop momenta may not have scalar product rules attached to them."];
			Abort[]
		];


		(*	Internal temporary name for the identified topologies.	*)
		topoTempName="dummyTmpTp";

		FCPrint[1,"FCLoopFindTopologies: Entering.", FCDoControl->optVerbose];
		FCPrint[3,"FCLoopFindTopologies: Entering with: ", expr, FCDoControl->optVerbose];

		If[	!OptionValue[FCI],
			(*	For large expressions FCI might require a considerable amount of time! *)
			time=AbsoluteTime[];
			FCPrint[1,"FCLoopFindTopologies: Applying FCI.", FCDoControl->optVerbose];
			ex = FCI[expr];
			optFinalSubstitutions = FCI[optFinalSubstitutions];
			FCPrint[1, "FCLoopFindTopologies: Done applying FCI, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose],

			ex = expr
		];

		(*
			If the input expression does not depend on the loop integrals, we might still want to process it,
			provided that there are extra propagators (e.g. cut propagators) to be added.
		*)
		If[ FreeQ2[ex,lmoms] && optExtraPropagators === {},
			Message[FCLoopFindTopologies::failmsg,"The input expression does not contain any loop integrals and there are no extra propagators to include!"];
			Abort[]
		];

		If[	TrueQ[optExtraPropagators =!= {}],

			(*	There are extra propagators to add.	*)
			optExtraPropagators = FCI[optExtraPropagators];

			If[	optFDS,
				time=AbsoluteTime[];
				FCPrint[1,"FCLoopFindTopologies: The extra propagators will be processed with FDS.", FCDoControl->optVerbose];
				allFADs = Cases2[optExtraPropagators,FeynAmpDenominator];
				allFADsSimp = FDS[#, FCI->True, Rename->False, ApartFF -> False, DetectLoopTopologies->False]&/@allFADs;
				FCPrint[1, "FCLoopFindTopologies: Done applying FDS, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
				ruleFADsSimp = Thread[Rule[allFADs,allFADsSimp]];
				FCPrint[3,"FCLoopFindTopologies: Final replacement rule for the propagators: ", ruleFADsSimp, FCDoControl->optVerbose];
				optExtraPropagators = optExtraPropagators /. Dispatch[ruleFADsSimp]
			];

			Which[
				(*	Add some propagators to the beginning and some to the end of each topology	*)
				MatchQ[optExtraPropagators, {{_FeynAmpDenominator ..}, {_FeynAmpDenominator ..}} | {{_FeynAmpDenominator ..}, {}} | {{}, {_FeynAmpDenominator ..}}],
					extraPropagatorsFirst = optExtraPropagators[[1]];
					extraPropagatorsLast = optExtraPropagators[[2]],

				(*	Add all propagators to the end of each topology	*)
				MatchQ[optExtraPropagators, {_FeynAmpDenominator ..}],
				extraPropagatorsFirst = {};
				extraPropagatorsLast = optExtraPropagators,
				True,
				Message[FCLoopFindTopologies::failmsg,"The list of the extra propagators is incorrect."];
				Abort[]
			],

			(*	No extra propagators to add.	*)
			extraPropagatorsFirst = {};
			extraPropagatorsLast = {}
		];

		If[	TrueQ[optOrdering =!= {}],

			(*	Special ordering of the propagators.	*)
			optOrdering = FCI[optOrdering];


			If[	optFDS,
				time=AbsoluteTime[];
				FCPrint[1,"FCLoopFindTopologies: The ordered propagators will be processed with FDS.", FCDoControl->optVerbose];
				allFADs = Cases2[optOrdering,FeynAmpDenominator];
				allFADsSimp = FDS[#, FCI->True, Rename->False, ApartFF -> False, DetectLoopTopologies->False]&/@allFADs;
				FCPrint[1, "FCLoopFindTopologies: Done applying FDS, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
				ruleFADsSimp = Thread[Rule[allFADs,allFADsSimp]];
				FCPrint[3,"FCLoopFindTopologies: Final replacement rule for the propagators: ", ruleFADsSimp, FCDoControl->optVerbose];
				optOrdering = optOrdering /. Dispatch[ruleFADsSimp]
			];

			Which[
				(*	Order the propagators at the beginning and at the end of each topology	*)
				MatchQ[optOrdering, {{_FeynAmpDenominator ..}, {_FeynAmpDenominator ..}} | {{_FeynAmpDenominator ..}, {}} | {{}, {_FeynAmpDenominator ..}}],
					orderingFirst = optOrdering[[1]];
					orderingLast = optOrdering[[2]],

				(*	Order all propagators at the end of each topology	*)
				MatchQ[optOrdering, {_FeynAmpDenominator ..}],
				orderingFirst = {};
				orderingLast = optOrdering,
				True,
				Message[FCLoopFindTopologies::failmsg,"The list of the ordered propagators is incorrect."];
				Abort[]
			],

			(*	No extra propagators to add.	*)
			orderingFirst = {};
			orderingLast = {}
		];

		FCPrint[3,"FCLoopFindTopologies: Ordered propagators at the front: ", orderingFirst, FCDoControl->optVerbose];
		FCPrint[3,"FCLoopFindTopologies: Ordered propagators at the back: ", orderingLast, FCDoControl->optVerbose];

		If[	Sort[orderingFirst]=!=Union[orderingFirst] || Sort[orderingLast]=!=Union[orderingLast] || Sort[Join[orderingFirst,orderingLast]] =!= Union[Join[orderingFirst,orderingLast]],
			Message[FCLoopFindTopologies::failmsg,"The list of the ordered propagators may not contain duplicates."];
			Abort[]
		];


		If[	TrueQ[optPreferredTopologies =!= {}],

			(*	There are predefined topologies to be used.	*)
			optPreferredTopologies = FCI[optPreferredTopologies];


			If[	!FCLoopValidTopologyQ[optPreferredTopologies],
				Message[FCLoopFindTopologies::failmsg,"The list of the preferred topologies is incorrect."];
				Abort[]
			];

			(*
				FDS helps to avoid cases when a propagator appears as 1/[(p1-p2)^2-m^2] in the list of the preferred topologies and as
				1/[(p2-p1)^2-m^2] in the original expression, so that the topology would not match.
			*)
			If[	optFDS,
				time=AbsoluteTime[];
				FCPrint[1,"FCLoopFindTopologies: The propagators in the list of the preferred topologies will be processed with FDS.", FCDoControl->optVerbose];
				allFADs = Cases2[optPreferredTopologies,FeynAmpDenominator];
				allFADsSimp = FDS[#, FCI->True, Rename->False, ApartFF -> False, DetectLoopTopologies->False]&/@allFADs;
				FCPrint[1, "FCLoopFindTopologies: Done applying FDS, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
				ruleFADsSimp = Thread[Rule[allFADs,allFADsSimp]];
				FCPrint[3,"FCLoopFindTopologies: Final replacement rule for the propagators: ", ruleFADsSimp, FCDoControl->optVerbose];
				optPreferredTopologies = optPreferredTopologies /. Dispatch[ruleFADsSimp]
			];

			(*realTopologies = optPreferredTopologies;*)
			namesPreferredTopologies = First/@optPreferredTopologies,

			namesPreferredTopologies ={};
		];


		(*	The input expression is rewritten as a linear combination of sets of denominators.	*)
		time=AbsoluteTime[];
		FCPrint[1,"FCLoopFindTopologies: Extracting unique denominators.", FCDoControl->optVerbose];
		Which[
				optFCLoopIsolate===True,
					tmp = FCLoopIsolate[ex, lmoms, FCI->True, Collecting-> optCollecting, Factoring -> False, Numerator -> False, Head -> loopDen,
						FCParallelize->optFCParallelize],
				MatchQ[optFCLoopIsolate,_Symbol] && optFCLoopIsolate=!=False,
					(*If the input is already isolated, we may skip the FCLoopIsolate step.*)
					loopDen = optFCLoopIsolate;
					tmp = ex,
				_,
					Message[FCLoopFindTopologies::failmsg, "Invalid value of the FCLoopIsolate option."];
					Abort[]
		];
		FCPrint[1, "FCLoopFindTopologies: Done extracting unique denominators, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];

		(*	Extract the piece that has no loop-momentum dependent denominators.	*)
		time=AbsoluteTime[];
		FCPrint[1,"FCLoopFindTopologies: Splitting loop from non-loop parts.", FCDoControl->optVerbose];
		If[	Head[tmp]=!=List,
			tmp= {tmp}
		];
		{denFreePart, denPart} = Transpose[FCSplit[#, {loopDen}, Expanding->False]&/@tmp];
		FCPrint[1, "FCLoopFindTopologies: Done splitting loop from non-loop parts, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];


		FCPrint[3, "FCLoopFindTopologies: denFreePart: ", denFreePart, FCDoControl->optVerbose];
		FCPrint[3, "FCLoopFindTopologies: denPart: ", denPart, FCDoControl->optVerbose];

		If[	MatchQ[denPart,{0..}],

			(* If there are no loop-momentum dependent denominators, there is nothing to do here.	*)
			finalRule={},

			(* Otherwise, here comes the main part.	*)

			denList = Cases2[denPart,loopDen];
			FCPrint[3, "FCLoopFindTopologies: List of the unique denominators: ", denList, FCDoControl->optVerbose];

			If[	Length[denList]===0,
				Message[FCLoopFindTopologies::failmsg, "The part with loop-momentum dependent denominators contains no denominators."];
				Abort[]
			];



			If[	optFDS,
				time=AbsoluteTime[];
				If[	$ParallelizeFeynCalc && optFCParallelize,
					FCPrint[1, "FCLoopFindTopologies: Calling FDS in parallel.", FCDoControl -> optVerbose];

					denListEval = ParallelMap[FDS[#,FCI->True, Rename->False, ApartFF -> False, DetectLoopTopologies->False]&,(denList/.loopDen->Identity),
						DistributedContexts -> None, Method->"ItemsPerEvaluation" -> Ceiling[N[Length[denList]/$KernelCount]/10]],

					FCPrint[1, "FCLoopFindTopologies: Calling FDS.", FCDoControl -> optVerbose];
					denListEval = FDS[#,FCI->True, Rename->False, ApartFF -> False, DetectLoopTopologies->False]&/@ (denList/.loopDen->Identity)
				];

				FCPrint[1, "FCLoopFindTopologies: Done calling FDS, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose],
				denListEval = (denList/.loopDen->Identity)
			];


			time=AbsoluteTime[];
			If[	$ParallelizeFeynCalc && optFCParallelize,
					FCPrint[1, "FCLoopFindTopologies: Calling FCLoopIntegralToPropagators in parallel.", FCDoControl -> optVerbose];
					With[{xxx = lmoms},
						ParallelEvaluate[FCParallelContext`FCLoopFindTopologies`lmoms = xxx; , DistributedContexts -> None]
					];

				denListEval = ParallelMap[FCLoopIntegralToPropagators[#,FCParallelContext`FCLoopFindTopologies`lmoms, FCI -> True, Tally -> True]&,denListEval, DistributedContexts -> None,
					Method->"ItemsPerEvaluation" -> Ceiling[N[Length[denListEval]/$KernelCount]/10]],

				FCPrint[1, "FCLoopFindTopologies: Calling FCLoopIntegralToPropagators.", FCDoControl -> optVerbose];
				denListEval = FCLoopIntegralToPropagators[#, lmoms, FCI -> True, Tally -> True]&/@denListEval;
			];
			FCPrint[1, "FCLoopFindTopologies: Done applying FCLoopIntegralToPropagators, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];

			FCPrint[3, "FCLoopFindTopologies: List of the unique denominators after FCLoopIntegralToPropagators: ", denListEval, FCDoControl->optVerbose];

			(*	Here we change the ordering of the propagators according to the opting Ordering	*)
			If[	orderingFirst=!={} || orderingLast=!={},
				time=AbsoluteTime[];
				FCPrint[1, "FCLoopFindTopologies: Changing the ordering of the propagators.", FCDoControl->optVerbose];
				check = denListEval;
				denListEval = Map[	(
									trp = Transpose[#];
									addF=selectMembers[orderingFirst,trp[[1]]];
									addL=selectMembers[orderingLast,trp[[1]]];
									addF=orderedSelectNotFree[#,addF];
									addL=orderedSelectNotFree[#,addL];
									trp = Complement[#,Join[addF,addL]];
									Join[addF,trp,addL]
									)&, denListEval];

				If[	Sort[Sort/@check] =!= Sort[Sort/@denListEval],
					Message[FCLoopFindTopologies::failmsg, "Failed to correctly reorder the propagators."];
					Abort[]
				];

				FCPrint[1, "FCLoopFindTopologies: Done changing the ordering of the propagators, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
				FCPrint[3, "FCLoopFindTopologies: List of the unique denominators with the new ordering: ", denListEval, FCDoControl->optVerbose];
			];


			If[	optFDS,
				time=AbsoluteTime[];
				FCPrint[1,"FCLoopFindTopologies: The propagators present in the expression will be processed with FDS.", FCDoControl->optVerbose];
				allFADs = Cases2[denListEval,FeynAmpDenominator];
				allFADsSimp = FDS[#, FCI->True, Rename->False, ApartFF -> False, DetectLoopTopologies->False]&/@allFADs;
				FCPrint[1, "FCLoopFindTopologies: Done applying FDS, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
				ruleFADsSimp = Thread[Rule[allFADs,allFADsSimp]];
				FCPrint[3,"FCLoopFindTopologies: Final replacement rule for the propagators: ", ruleFADsSimp, FCDoControl->optVerbose];
				denListEval = denListEval /. Dispatch[ruleFADsSimp]
			];

			If[	extraPropagatorsFirst=!={} || extraPropagatorsLast=!={},
				(*	Add the extra propagators here	*)
				denListEval = Map[	(
									trp = Transpose[#];
									addF=SelectFree[extraPropagatorsFirst,trp[[1]]];
									addL=SelectFree[extraPropagatorsLast,trp[[1]]];
									arrayF=ConstantArray[1,Length[addF]];
									arrayL=ConstantArray[1,Length[addL]];
									GLI[topoHead[Join[addF,trp[[1]],addL]], Join[arrayF,trp[[2]],arrayL] ]
									)&, denListEval],

				(* No extra propagators to be added *)
				denListEval = Map[(trp = Transpose[#]; GLI[topoHead[trp[[1]]], Join[trp[[2]]] ] ) &, denListEval]
			];
			FCPrint[3, "FCLoopFindTopologies: List of the unique denominators in the raw GLI notation: ", denListEval, FCDoControl->optVerbose];


			topoList = Sort[Cases2[denListEval, topoHead], (Length[#1[[1]]] > Length[#2[[1]]]) &];

			If[	Length[topoList]===0,
				Message[FCLoopFindTopologies::failmsg, "The part with the loop-momentum dependent denominators contains no topologies."];
				Abort[]
			];

			(*	Check that we have no topologies with overdetermined bases of propagators.	*)
			If[	!OptionValue[FCLoopBasisOverdeterminedQ],

				If[	TrueQ[OptionValue["NonstandardPropagators"]],

					FCPrint[0, "Some topology candidates contain GFADs. To avoid false positives, those will not be checked with FCLoopBasisOverdeterminedQ.", FCDoControl->optVerbose];

					overDetermined = Map[FCLoopBasisOverdeterminedQ[Times@@#,lmoms,FCI->True]&, SelectFree[(topoList/.topoHead->Identity),GenericPropagatorDenominator]],

					overDetermined = Map[FCLoopBasisOverdeterminedQ[Times@@#,lmoms,FCI->True]&, (topoList/.topoHead->Identity)]
				];



				If[	overDetermined=!={} && Union[overDetermined]=!={False},
					Message[FCLoopFindTopologies::failmsg,"The input expression contains integrals that require partial fractioning."];
					Abort[]
				]
			];


			time=AbsoluteTime[];
			FCPrint[1,"FCLoopFindTopologies: Processing the topologies.", FCDoControl->optVerbose];


			topoList2 = MapIndexed[(

				momenta = Union[Cases[MomentumExpand[#1[[1]]],Momentum[m_,___]:>m,Infinity]];
				emoms = SelectFree[momenta,lmoms];
				spsFromDownValues = SelectFree[FCGetScalarProducts[emoms,SetDimensions->optSetDimensions],{TemporalMomentum,Polarization}];

				spsFromDownValues = spsFromDownValues/.Dispatch[optFinalSubstitutions];

				FCTopology[topoTempName <> ToString[First[#2]], #1[[1]], Intersection[momenta,lmoms], emoms, Join[optFinalSubstitutions,spsFromDownValues], {}]
				)&,
				topoList];
			ruleGLI = topoList2 /. FCTopology[x_, y_, ___] :> Rule[topoHead[y], x];
			denListEval = denListEval /. Dispatch[ruleGLI];

			FCPrint[3, "FCLoopFindTopologies: Topology candidates: ", topoList2, FCDoControl->optVerbose];
			FCPrint[3, "FCLoopFindTopologies: List of the unique denominators in the GLI notation: ", denListEval, FCDoControl->optVerbose];

			If[	!MatchQ[denListEval,{GLI[_String,{__}]..}] || (Length[topoList2]=!=Length[ruleGLI]),
				Message[FCLoopFindTopologies::failmsg,"Something went wrong while processing the topologies."];
				Abort[]

			];
			FCPrint[1, "FCLoopFindTopologies: Done processing the topologies, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];


			time=AbsoluteTime[];

			FCPrint[1,"FCLoopFindTopologies: Identifying the subtopologies.", FCDoControl->optVerbose];
			time0=AbsoluteTime[];

			(* By putting the preferred topologies first, we are prioritizing them in the selection procedure *)
			allToposToCheck = Join[optPreferredTopologies,topoList2];
			If[	$ParallelizeFeynCalc && optFCParallelize,
				FCPrint[1, "FCLoopFindTopologies: Applying findSubtopologies in parallel.", FCDoControl -> optVerbose];
				With[{xxx = allToposToCheck},
						ParallelEvaluate[FCParallelContext`FCLoopFindTopologies`allToposToCheck = xxx; , DistributedContexts -> None]
					];
				relatedSubtopologies = ParallelMap[findSubtopologies[#,FCParallelContext`FCLoopFindTopologies`allToposToCheck]&,topoList2, DistributedContexts -> None,
					Method->"ItemsPerEvaluation" -> Ceiling[N[Length[topoList2]/$KernelCount]/10]],

				FCPrint[1, "FCLoopFindTopologies: Applying findSubtopologies.", FCDoControl -> optVerbose];
				relatedSubtopologies = Map[findSubtopologies[#,allToposToCheck]&,topoList2]
			];
			FCPrint[1, "FCLoopFindTopologies: Done applying findSubtopologies, timing: ", N[AbsoluteTime[] - time0, 4], FCDoControl->optVerbose];

			relatedSubtopologies = Thread[rule[topoList2,relatedSubtopologies]];
			matchedSubtopologies = relatedSubtopologies /. rule[_, {_}] :> Unevaluated[Sequence[]];

			(*	List of the topologies that are not subtopologies.	*)
			realTopologies = Sort[Complement[relatedSubtopologies, matchedSubtopologies] /. rule[a_, {a_}] :> a];

			(*Using First might note be the best choice when it comes to minimizing the total number of topologies *)
			matchedSubtopologies = Map[{First[SelectFree[#[[2]], #[[1]]]], #[[1]]} &, matchedSubtopologies[[1 ;;]]];

			preferredTopologiesPresent = Union[Join[Intersection[optPreferredTopologies, realTopologies],Intersection[optPreferredTopologies,First/@matchedSubtopologies]]];

			(* Add present preferred topologies to the list of the occurring topologies *)
			realTopologies = Union[realTopologies,preferredTopologiesPresent];

			(* Only the names are needed here *)

			preferredTopologiesPresent = First/@preferredTopologiesPresent;
			FCPrint[3, "FCLoopFindTopologies: realTopologies: ", realTopologies, FCDoControl->optVerbose];

			FCPrint[3,"FCLoopFindTopologies: preferredTopologiesPresent: ", preferredTopologiesPresent, FCDoControl->optVerbose];

			FCPrint[3,"FCLoopFindTopologies: Identified subtopologies: ", matchedSubtopologies, FCDoControl->optVerbose];



			If[	matchedSubtopologies=!={},

				time0=AbsoluteTime[];

				If[	$ParallelizeFeynCalc && optFCParallelize,
				FCPrint[1, "FCLoopFindTopologies: Applying FCLoopValidTopologyQ in parallel.", FCDoControl -> optVerbose];

				check = ParallelMap[FCLoopValidTopologyQ[#]&,matchedSubtopologies, DistributedContexts -> None,
					Method->"ItemsPerEvaluation" -> Ceiling[N[Length[matchedSubtopologies]/$KernelCount]/10]],

				FCPrint[1, "FCLoopFindTopologies: Applying FCLoopValidTopologyQ.", FCDoControl -> optVerbose];
				check = (FCLoopValidTopologyQ/@matchedSubtopologies);
				];
				FCPrint[1, "FCLoopFindTopologies: Done applying FCLoopValidTopologyQ, timing: ", N[AbsoluteTime[] - time0, 4], FCDoControl->optVerbose];

				If[	Union[check]=!={True},
					Message[FCLoopFindTopologies::failmsg,"The list of the identified subtopologies is incorrect."];
					Abort[]
				]
			];

			FCPrint[1, "FCLoopFindTopologies: Done identifying the subtopologies, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];

			FCPrint[3, "FCLoopFindTopologies: matchedSubtopologies: ", matchedSubtopologies, FCDoControl->optVerbose];
			FCPrint[3, "FCLoopFindTopologies: realTopologies: ", realTopologies, FCDoControl->optVerbose];

			(*
				It is not guaranteed that the preferred topologies are indeed present in the expression. If not,
				we need to remove them from the list of the final topologies.
			*)

			If[	namesPreferredTopologies=!={},

				preferredTopologiesAbsent = Complement[namesPreferredTopologies, preferredTopologiesPresent];

				FCPrint[3, "FCLoopFindTopologies: preferredTopologiesAbsent: ", preferredTopologiesAbsent, FCDoControl->optVerbose];

				tmp2 = {
					SelectFree[realTopologies, preferredTopologiesAbsent],
					SelectFree[namesPreferredTopologies, preferredTopologiesAbsent]
				};

				FCPrint[3, "FCLoopFindTopologies: tmp2: ", tmp2, FCDoControl->optVerbose];

				If[	Length[tmp2[[1]]]=!=Length[realTopologies],
					FCPrint[0, "The following preferred topologies are not present in the input expression: ", preferredTopologiesAbsent/. topoName->Identity, FCDoControl->optVerbose];
				];

				{realTopologies, namesPreferredTopologies} = tmp2

			];

			FCPrint[3, "FCLoopFindTopologies: Identified subtopologies: ", matchedSubtopologies, FCDoControl->optVerbose];
			FCPrint[3, "FCLoopFindTopologies: Final topologies: ", realTopologies, FCDoControl->optVerbose];


			FCPrint[0, "FCLoopFindTopologies: Number of the initial candidate topologies: ", Length[topoList2], FCDoControl->optVerbose];
			FCPrint[0, "FCLoopFindTopologies: Number of the identified unique topologies: ", Length[realTopologies], FCDoControl->optVerbose];
			FCPrint[0, "FCLoopFindTopologies: Number of the preferred topologies among the unique topologies: ", Length[namesPreferredTopologies], FCDoControl->optVerbose];
			FCPrint[0, "FCLoopFindTopologies: Number of the identified subtopologies: ", Length[matchedSubtopologies]-Length[namesPreferredTopologies], FCDoControl->optVerbose];


			rulesMatchedSubtopologies = FCLoopCreateRuleGLIToGLI[Sequence @@ #, FCI -> True] & /@ matchedSubtopologies;

			(*	Check that there are no overlapping rules.	*)
			time=AbsoluteTime[];
			FCPrint[1,"FCLoopFindTopologies: Checking the consistency of the obtained GLI rules.", FCDoControl->optVerbose];
			check = Map[First[First[#]] &, rulesMatchedSubtopologies];
			If[	Sort[check] =!= Union[check],
				Message[FCLoopFindTopologies::failmsg, "The set of rules contains overlapping rules."];
				Abort[]
			];
			FCPrint[1, "FCLoopFindTopologies: Done checking the consistency of the obtained GLI rules, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];


			time=AbsoluteTime[];
			FCPrint[1,"FCLoopFindTopologies: Creating the final replacement rule.", FCDoControl->optVerbose];
			denListEval = denListEval /. Dispatch[rulesMatchedSubtopologies];
			finalRule = Thread[Rule[denList,denListEval]];
			FCPrint[1, "FCLoopFindTopologies: Done creating the final replacement rule, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
		];


		(*	Take care of the piece free of FADs.	*)
		If[ !MatchQ[denFreePart,{0..}],

			time=AbsoluteTime[];
			FCPrint[1,"FCLoopFindTopologies: Handling the loop-momentum denominator free part of the expression.", FCDoControl->optVerbose];

			If[	Length[realTopologies]===0,

				(*	This assumes that denPart is zero.	*)
				realTopologies = {FCTopology[topoTempName<>"1", Join[extraPropagatorsFirst,extraPropagatorsLast]]};

				realTopologies = MapIndexed[(
				momenta = Union[Cases[MomentumExpand[#[[2]]],Momentum[m_,___]:>m,Infinity]];
				FCTopology[#[[1]], #[[2]], Intersection[momenta,lmoms], SelectFree[momenta,lmoms], optFinalSubstitutions, {}]
				)&,
				realTopologies];

				denFreePart = denFreePart GLI[topoTempName<>"1", Join[ConstantArray[1,Length[extraPropagatorsFirst]],ConstantArray[1,Length[extraPropagatorsLast]]]],

				(*	If denPart is not zero, we can just take the first identified topology.	*)
				denFreeTopoName = realTopologies[[1]][[1]];
				denFreePart = denFreePart*GLI[denFreeTopoName, Join[
					ConstantArray[1,Length[extraPropagatorsFirst]],
					ConstantArray[0,Length[realTopologies[[1]][[2]]]-Length[extraPropagatorsFirst]-Length[extraPropagatorsLast]],
					ConstantArray[1,Length[extraPropagatorsLast]]
				]]
			];
			FCPrint[1, "FCLoopFindTopologies: Done handling the loop-momentum denominator free part of the expression, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
		];


		time=AbsoluteTime[];
		FCPrint[1,"FCLoopFindTopologies: Intorducing final names for the identified topologies.", FCDoControl->optVerbose];
		(*	This is the final renaming of the topologies according to the prescription given in the option Names.	*)

		Switch[
			optNames,
			_String,
				newNames=Table[optNames<>ToString[i],{i,1,Length[realTopologies]-Length[namesPreferredTopologies]}],
			_Symbol,
				newNames=Table[ToExpression[ToString[optNames]<>ToString[i]],{i,1,Length[realTopologies]-Length[namesPreferredTopologies]}],
			_Function,
				newNames=Table[optNames[i],{i,1,Length[realTopologies]-Length[namesPreferredTopologies]}],
			_,
			Message[FCLoopFindTopologies::failmsg,"Unknown value of the Names option."];
			Abort[]
		];

		If[	namesPreferredTopologies=!={} && (Sort[Join[namesPreferredTopologies,newNames]] =!= Union[namesPreferredTopologies,newNames]),
			Message[FCLoopFindTopologies::failmsg, "Some names of the preferred topologies collide with the names of the new identified topologies."];
			Abort[]
		];

		(*	It is important that we do not change the names of the preferred topologies!	*)
		oldNames = SelectFree[First/@realTopologies,namesPreferredTopologies];
		ruleNames=Thread[Rule[oldNames,newNames]];
		finalTopologies = realTopologies /. Dispatch[ruleNames];

		If[	Intersection[First/@finalTopologies,oldNames]=!={},
			Message[FCLoopFindTopologies::failmsg, "The final list of the topologies still contains temporary names."];
			Abort[]
		];

		FCPrint[1, "FCLoopFindTopologies: Done intorducing the final names for the identified topologies, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];


		If[	OptionValue[MomentumCombine],
			time=AbsoluteTime[];
			FCPrint[1,"FCLoopFindTopologies: Applying MomentumCombine.", FCDoControl->optVerbose];
			finalTopologies = MomentumCombine[finalTopologies,FCI->True,FV->False,LC->False,FCParallelize-> optFCParallelize];
			FCPrint[1, "FCLoopFindTopologies: Done applying MomentumCombine, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
		];

		FCPrint[3, "FCLoopFindTopologies: Final list of the identified topologies: ", finalTopologies, FCDoControl->optVerbose];

		If[	!OptionValue[FCLoopScalelessQ],
			time=AbsoluteTime[];
			FCPrint[1, "FCLoopFindTopologies: Identifying scaleless topologies.", FCDoControl->optVerbose];

			If[	!FreeQ[finalTopologies, GenericPropagatorDenominator],
				FCPrint[0, "FCLoopFindTopologies: Some topology candidates contain GFADs. To avoid false positives, those will not be checked with FCLoopScalelessQ.", FCDoControl->optVerbose];
				finalTopologiesCheckLhs = SelectFree[finalTopologies,GenericPropagatorDenominator],
				finalTopologiesCheckLhs = finalTopologies
			];

			If[finalTopologiesCheckLhs=!={},

				time0=AbsoluteTime[];
				If[	$ParallelizeFeynCalc && optFCParallelize,
					FCPrint[1, "FCLoopFindTopologies: Applying FCLoopScalelessQ in parallel.", FCDoControl -> optVerbose];

					finalTopologiesCheckRhs = ParallelMap[FCLoopScalelessQ[#]&,finalTopologiesCheckLhs, DistributedContexts -> None,
						Method->"ItemsPerEvaluation" -> Ceiling[N[Length[finalTopologiesCheckLhs]/$KernelCount]/10]],

					FCPrint[1, "FCLoopFindTopologies: Applying FCLoopScalelessQ.", FCDoControl -> optVerbose];
					finalTopologiesCheckRhs = FCLoopScalelessQ/@finalTopologiesCheckLhs
				];
				FCPrint[1, "FCLoopFindTopologies: Done applying FCLoopScalelessQ, timing: ", N[AbsoluteTime[] - time0, 4], FCDoControl->optVerbose];

				scalelessTopologies = Thread[Rule[finalTopologiesCheckLhs,finalTopologiesCheckRhs]]  /. {
							Rule[_FCTopology, False] :> Unevaluated[Sequence[]],
							Rule[a_FCTopology, True] :> First[a]},

				scalelessTopologies={}
			];

			If[	scalelessTopologies=!={},
				FCPrint[2, "FCLoopFindTopologies: Follwing identified topologies are scaleless and will be set to zero: ",
					First/@SelectNotFree[finalTopologies,scalelessTopologies], FCDoControl->optVerbose];

				finalTopologies = SelectFree[finalTopologies,scalelessTopologies];
				ruleScalelessTopologies = Map[Rule[GLI[#,_],0]&,scalelessTopologies]
			];
			FCPrint[1, "FCLoopFindTopologies: Done identifying scaleless topologies, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
		];

		time=AbsoluteTime[];
		FCPrint[1, "FCLoopFindTopologies: Assembling the final result.", FCDoControl->optVerbose];
		exFinal = (denFreePart+denPart)/.Dispatch[finalRule]/.Dispatch[ruleNames]/.Dispatch[ruleScalelessTopologies];
		FCPrint[1, "FCLoopFindTopologies: Done assembling the final result, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];

		If[	optCollecting,
				time=AbsoluteTime[];
				FCPrint[1,"FCLoopFindTopologies: Collecting w.r.t the unique denominators.", FCDoControl->optVerbose];
				exFinal = Collect2[exFinal,GLI,Factoring->optFactoring,IsolateNames->OptionValue[IsolateNames],IsolateFast->OptionValue[IsolateFast],
				Head->optHead, FCParallelize-> optFCParallelize];
				FCPrint[1, "FCLoopFindTopologies: Done collecting w.r.t the unique denominators, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
		];

		If[	OptionValue[FeynAmpDenominatorExplicit],
			time=AbsoluteTime[];
			FCPrint[1,"FCLoopFindTopologies: Applying FeynAmpDenominatorExplicit.", FCDoControl->optVerbose];
			exFinal = FeynAmpDenominatorExplicit[exFinal,FCI->True];
			FCPrint[1, "FCLoopFindTopologies: Done applying FeynAmpDenominatorExplicit, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
		];



		If[Head[ex]=!=List && Head[exFinal]===List && Length[exFinal]===1,
			exFinal=First[exFinal]
		];

		FCPrint[0, "FCLoopFindTopologies: ", FeynCalc`Package`FCStyle["Final number of found topologies: ", {Darker[Green,0.55], Bold}], Length[finalTopologies], FCDoControl->optVerbose];

		res = {exFinal,finalTopologies}  /. topoName->Identity;

		If[	OptionValue[FCLoopGetKinematicInvariants],
			kinInvs = Union[Flatten[FCLoopGetKinematicInvariants[finalTopologies, FCFeynmanPrepare->!OptionValue["NonstandardPropagators"]]]];

			If[	kinInvs=!={},
				check = ToString /@ kinInvs;

				If[!MatchQ[LowerCaseQ /@ StringReplace[check,"1"|"2"|"3"|"4"|"5"|"6"|"7"|"8"|"9"|"0"->""], {True...}],
					FCPrint[0, "FCLoopFindTopologies: ",FCStyle["Your topologies depend on the follwing kinematic invariants that are not all entirely lowercase: ", {Darker[Yellow,0.55], Bold}], check, FCDoControl->optVerbose];
					FCPrint[0, "FCLoopFindTopologies: ",FCStyle["This may lead to issues if these topologies are meant to be processed using tools such as FIRE, KIRA or Fermat.", {Darker[Yellow,0.55], Bold}], FCDoControl->optVerbose];
				];
			];
		];

		If[ OptionValue[FCE],
			res = FCE[res]
		];

		FCPrint[1,"FCLoopFindTopologies: Leaving.", FCDoControl->optVerbose];

		res


];

orderedSelectNotFree[_List, {}]:=
	{};

orderedSelectNotFree[props_List, names_List]:=
	Flatten[Join[SelectNotFree[props,#]&/@names],1]/;names=!={}

selectMembers[small_List,large_List]:=
	Select[small, MemberQ[large, #] &];



findSubtopologies[currTopo_, list_] :=
	Map[If[SubsetQ[#[[2]], currTopo[[2]]] === True,
			#,
			Unevaluated[Sequence[]]
		]&, list];

End[]

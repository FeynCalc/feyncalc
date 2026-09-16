(* ::Package:: *)

(* ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ *)

(* :Title: FCLoopApplyTopologyMappings										*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2026 Rolf Mertig
	Copyright (C) 1997-2026 Frederik Orellana
	Copyright (C) 2014-2026 Vladyslav Shtabovenko
*)

(*
	:Summary:  	Applyies known mappings between topologies

				Supports parallel evaluation [X]
*)

(* ------------------------------------------------------------------------ *)

FCLoopApplyTopologyMappings::usage =
"FCLoopApplyTopologyMappings[expr, {mappings, topos}] applies mappings between
topologies obtained using FCLoopFindTopologyMappings to the output of
FCLoopFindTopologies denoted as expr. The argument topos denotes the final set
of topologies present in the expression.

Instead of {mappings, topos} one can directly use the output
FCLoopFindTopologyMappings.

By default the function will attempt to rewrite all the occurring loop
integrals as GLIs. If you just want to apply the mappings without touching the
remaining scalar products,  set the option FCLoopCreateRulesToGLI to False.
Even when all scalar products depending on loop momenta are rewritten as GLIs,
you can still suppress the step of multiplying out products
of GLIs by setting the option GLIMultiply to False.

If there are no mappings to apply and you merely want to have the output that
only involves GLIs, you can call the function as
FCLoopApplyTopologyMappings[expr, {{}, topos}] or just
FCLoopApplyTopologyMappings[expr, topos].";

FCLoopApplyTopologyMappings::failmsg =
"Error! FCLoopApplyTopologyMappings has encountered a fatal problem and must abort the computation. \
The problem reads: `1`"

FCLoopApplyTopologyMappings::lmoms =
"Warning! FCLoopApplyTopologyMappings failed to eliminate all loop momenta in the expression."

Begin["`Package`"]
End[]

Begin["`FCLoopApplyTopologyMappings`Private`"]

Options[FCLoopApplyTopologyMappings] = {
	Collecting					-> True,
	ExpandScalarProduct			-> True,
	FCE 						-> False,
	FCI 						-> False,
	FCLoopCreateRulesToGLI		-> True,
	FCParallelize				-> False,
	FCVerbose 					-> False,
	Factoring 					-> {Factor2, 5000},
	GLIMultiply					-> True,
	Head						-> FCGV["GLIProduct"],
	IsolateNames				-> False,
	PreferredTopologies			-> {},
	TimeConstrained 			-> 3
};


FCLoopApplyTopologyMappings[expr_, toposRaw:{__FCTopology}, opts:OptionsPattern[]] :=
	FCLoopApplyTopologyMappings[expr, {{}, toposRaw}, opts];

FCLoopApplyTopologyMappings[expr_, {mappings_List, toposRaw_List}, OptionsPattern[]] :=
	Block[{	ex, res, time, uniqueProductsList, tmp, repRule, optFCLoopCreateRulesToGLI, rule,
			topos, optHead, rulesToGLI, topoIDs, rulesToGLIFinal, sps, spsEval, ruleSP, optVerbose,
			lmoms, repRuleExtra, aux, optFCParallelize, optTimeConstrained, optFactoring, optIsolateNames},

		If[	OptionValue[FCVerbose] === False,
			optVerbose = $VeryVerbose,
			If[MatchQ[OptionValue[FCVerbose], _Integer],
			optVerbose = OptionValue[FCVerbose]];
		];

		optHead 					= OptionValue[Head];
		optFCLoopCreateRulesToGLI	= OptionValue[FCLoopCreateRulesToGLI];
		optFCParallelize			= OptionValue[FCParallelize];
		optTimeConstrained			= OptionValue[TimeConstrained];
		optFactoring				= OptionValue[Factoring];
		optIsolateNames				= OptionValue[IsolateNames];


		If[	!OptionValue[FCI],
			(*	For large expressions FCI might require a considerable amount of time! *)
			time=AbsoluteTime[];
			FCPrint[1,"FCLoopApplyTopologyMappings: Applying FCI.", FCDoControl->optVerbose];
			{ex, topos} = FCI[{expr,toposRaw}];
			FCPrint[1, "FCLoopApplyTopologyMappings: Done applying FCI, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose],
			{ex, topos} = {expr,toposRaw}
		];

		If[	TrueQ[!FreeQ[ex,optHead]],
			tmp = ex;
			uniqueProductsList = Cases2[tmp,optHead],

			time=AbsoluteTime[];
			FCPrint[1,"FCLoopApplyTopologyMappings: Applying Collect2.", FCDoControl->optVerbose];
			tmp = Collect2[ex,GLI,Factoring->optFactoring,Head -> {Identity,optHead},TimeConstrained->optTimeConstrained, FCParallelize->optFCParallelize];
			uniqueProductsList = Cases2[tmp,optHead];
			FCPrint[1, "FCLoopApplyTopologyMappings: Collect2 done, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
		];

		FCPrint[3,"FCLoopApplyTopologyMappings: Unique products of GLIs and scalar products: ", uniqueProductsList , FCDoControl->optVerbose];

		If[	uniqueProductsList==={},
			(*Nothing to do*)
			FCPrint[1, "FCLoopApplyTopologyMappings: Leaving.", FCDoControl->optVerbose];
			res = ex;
			If[	OptionValue[FCE],
				res = FCE[res]
			];
			Return[res]
		];

		(*TODO More checks ...*)
		time=AbsoluteTime[];
		FCPrint[1,"FCLoopApplyTopologyMappings: Creating initial replacement rules for the products.", FCDoControl->optVerbose];

		If[	TrueQ[mappings==={}],
			aux = Map[List[#,{},{}]&,topos],
			aux = mappings
		];

		repRule = Map[applyMapping[(SelectNotFree[uniqueProductsList, #[[1]][[1]]]), #, rule] &, aux];

		(*
			repRule is a list of mappings where the number of entries corresponds to the number
			of topologies that can be mapped to other topologies.
		*)

		FCPrint[3,"FCLoopApplyTopologyMappings: repRule: ", repRule, FCDoControl->optVerbose];

		aux = Complement[uniqueProductsList,First/@Flatten[repRule]];

		If[	Length[uniqueProductsList]=!=Length[aux]+Length[Flatten[repRule]],
				Message[FCLoopApplyTopologyMappings::failmsg,"The number of replacement rules does not match the number of the relevant terms."];
				Abort[]
			];

		(*
			This is for topologies that remain unchanged, e.g. topologies to which other topologies are mapped.
		*)
		repRuleExtra = Thread[Rule[aux,aux]];

		repRule = Flatten[repRule] /. rule->Rule;
		FCPrint[1, "FCLoopApplyTopologyMappings: Done creating rules, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
		FCPrint[2, "FCLoopApplyTopologyMappings: Generated ", Length[repRule], " initial replacement rules", FCDoControl->optVerbose];
		FCPrint[3, "FCLoopApplyTopologyMappings: Replacement rules: ",repRule, FCDoControl->optVerbose];

		If[	TrueQ[optFCLoopCreateRulesToGLI=!=False],
			time=AbsoluteTime[];
			FCPrint[1,"FCLoopApplyTopologyMappings: Rewriting numerators with loop momenta as GLIs.", FCDoControl->optVerbose];

			repRule = Join[repRule,repRuleExtra];
			rulesToGLI = FCLoopCreateRulesToGLI[topos,FCI->True];

			FCPrint[3,"FCLoopApplyTopologyMappings: Replacement rules for numerators in terms of GLIs: ", rulesToGLI, FCDoControl->optVerbose];

			topoIDs = First[(Last[#] /. optHead[_, x_] :> x)] & /@ (repRule);

			If[	!SubsetQ[First/@topos, Union[topoIDs]],
				Message[FCLoopApplyTopologyMappings::failmsg,"Missing topologies present in the input expression: " <>
					ToString[Union[topoIDs],InputForm] <> " is not a subset of " <> ToString[First/@topos,InputForm]] ;
				Abort[]
			];

			rulesToGLIFinal= Map[First[SelectNotFree[rulesToGLI,#]]&,topoIDs];

			FCPrint[3, "FCLoopApplyTopologyMappings: Final rules for numerators: ", rulesToGLIFinal, FCDoControl->optVerbose];

			If[	OptionValue[ExpandScalarProduct],
				sps = Cases2[Last/@repRule, Pair,CartesianPair];
				spsEval = ExpandScalarProduct[sps,FCI->True];
				ruleSP = Thread[Rule[sps,spsEval]],
				ruleSP = {}
			];

			repRule = MapThread[Rule[First[#1],Last[#1]/. Dispatch[ruleSP] /. #2  ]&, {repRule,rulesToGLIFinal}];

			FCPrint[1, "FCLoopApplyTopologyMappings: Done rewriting numerators, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
			FCPrint[3, "FCLoopApplyTopologyMappings: Replacement rule: ",  repRule, FCDoControl->optVerbose];

			If[	OptionValue[GLIMultiply],
				time=AbsoluteTime[];

				If[	$ParallelizeFeynCalc && optFCParallelize,
					FCPrint[1,"FCLoopApplyTopologyMappings: Rewriting remaining products of GLIs in parallel.", FCDoControl->optVerbose];
					With[{xxx = optHead},
						ParallelEvaluate[FCParallelContext`FCLoopApplyTopologyMappings`optHead = xxx;, DistributedContexts -> None]
					];

					repRule = ParallelMap[Rule[First[#],Expand2[Last[#]/. FCParallelContext`FCLoopApplyTopologyMappings`optHead->Times,GLI]/.GLI->GLIMultiply/.GLIMultiply->GLI]&,repRule,
						DistributedContexts -> None,
						Method->"ItemsPerEvaluation" -> Ceiling[N[Length[repRule]/$KernelCount]/10]
						],

					FCPrint[1, "FCLoopApplyTopologyMappings: Rewriting remaining products of GLIs.", FCDoControl->optVerbose];
					repRule = Map[Rule[First[#],Expand2[Last[#]/. optHead->Times,GLI]/.GLI->GLIMultiply/.GLIMultiply->GLI]&,repRule];
				];
				FCPrint[1, "FCLoopApplyTopologyMappings: Done rewriting products of GLIs, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
			];

		];


		FCPrint[3, "FCLoopApplyTopologyMappings: Final replacement rule: ",  repRule, FCDoControl->optVerbose];
		time = AbsoluteTime[];
		FCPrint[1,"FCLoopApplyTopologyMappings: Applying the final replacement rule.", FCDoControl->optVerbose];
		res = tmp /. Dispatch[repRule] ;
		FCPrint[1, "FCLoopApplyTopologyMappings: Done applying the final replacement rule, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];

		If[	OptionValue[GLIMultiply] && optFCLoopCreateRulesToGLI,
			FCPrint[1,"FCLoopApplyTopologyMappings: Checking for the remaining loop momenta.", FCDoControl->optVerbose];
			time = AbsoluteTime[];
			lmoms = Union[Flatten[#[[3]]&/@topos]];
			If[	!FreeQ2[res,lmoms],
				Message[FCLoopApplyTopologyMappings::lmoms]
			];
			FCPrint[1, "FCLoopApplyTopologyMappings: Done checking for the remaining loop momenta, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
		];

		If[	OptionValue[Collecting] && optFCLoopCreateRulesToGLI,
			FCPrint[1,"FCLoopApplyTopologyMappings: Collecting w.r.t. GLIs.", FCDoControl->optVerbose];
			time = AbsoluteTime[];
			res = Collect2[res,GLI,Factoring->optFactoring,TimeConstrained->optTimeConstrained,IsolateNames->optIsolateNames,
				FCParallelize->optFCParallelize];
			FCPrint[1, "FCLoopApplyTopologyMappings: Done collecting w.r.t. GLIs, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
		];

		If[	OptionValue[FCE],
			res = FCE[res]
		];

		FCPrint[1, "FCLoopApplyTopologyMappings: Leaving.", FCDoControl->optVerbose];

		res

	];

applyMapping[terms_List, mappingRules_List, rule_] :=
	Map[rule[#, # /. Dispatch[mappingRules[[2]]] /. Dispatch[mappingRules[[3]]]] &, terms]

FCPrint[1,"FCLoopApplyTopologyMappings.m loaded."];
End[]

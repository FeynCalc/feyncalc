(* ::Package:: *)

(* ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ *)

(* :Title: MatrixChainJoin													*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2025 Rolf Mertig
	Copyright (C) 1997-2025 Frederik Orellana
	Copyright (C) 2014-2025 Vladyslav Shtabovenko
*)

(* :Summary:	Joins chains of arbitrary matrices with explicit
				indices into index free chains								*)

(* ------------------------------------------------------------------------ *)

MatrixChainJoin::usage =
"MatrixChainJoin[exp,chainHead,extraHeads] joins chains of matrices with explicit
indices wrapped with a head chainHead. A matrix M^a_ij should be represented as
chainHead[M[indHead1[a,dim1]],indHead2[i,dim2],indHead2[j,dim2]]. The index
heads indHead1 and indHead2 should be given as a list in the argument extraHeads.
The function will then join matrix indices to form chains that can be further
simplified using customized functions.";

MatrixChainJoin::failmsg =
"Error! MatrixChainJoin has encountered a fatal problem and must abort the computation. \
The problem reads: `1`"

MatrixChainJoin::sumover =
"Warning! The expression contains an explicit summation in the form of FeynArts' SumOver";

(* ------------------------------------------------------------------------ *)

Begin["`Package`"]
End[]

Begin["`MatrixChainJoin`Private`"]

Options[MatrixChainJoin] = {
	Collecting			-> True,	
	FCJoinDOTs			-> True,
	Expanding			-> True,
	DotSimplify			-> True,	
	FCE 				-> False,
	ExceptHeads 		-> {},
	FCI 				-> False,
	FCVerbose			-> False,
	Factoring			-> {Factor2, 5000},
	Head				-> Identity,
	Isolate				-> False,
	IsolateFast			-> False,
	IsolateNames		-> KK,
	"ExpandNestedDOTs"	-> False,
	"MatrixProperties" 	-> {},
	Trace				-> FCGV["MatrixTrace"],
	TimeConstrained		-> 3,
	Transpose			-> FCGV["Transposed"],
	Function			-> Identity
};
(*
MatrixChainJoin[a_ == b_, relevantHeadsRaw_List, indexDelta_Symbol, chainHead_, opts:OptionsPattern[]] :=
	MatrixChainJoin[a,relevantHeadsRaw, indexDelta, chainHead, opts] == MatrixChainJoin[b,relevantHeadsRaw, indexDelta, chainHead, opts];

MatrixChainJoin[expr_List,  relevantHeads_List, indexDelta_Symbol,  chainHead_, opts:OptionsPattern[]]:=
	MatrixChainJoin[#, relevantHeads, indexDelta, chainHead, opts]&/@expr;
*)

MatrixChainJoin[expr_List, chainHead_Symbol, extraHeads_List/;!OptionQ[extraHeads], opts:OptionsPattern[]] :=
	Block[{optVerbose, res, time},

		If [OptionValue[FCVerbose]===False,
			optVerbose=$VeryVerbose,
			If[MatchQ[OptionValue[FCVerbose], _Integer],
				optVerbose=OptionValue[FCVerbose]
			];
		];
		time = AbsoluteTime[];

		FCPrint[1, "MatrixChainJoin: Entering.", FCDoControl->optVerbose];

		If[	$ParallelizeFeynCalc && OptionValue[FCParallelize],
			FCPrint[1,"MatrixChainJoin: Applying MatrixChainJoin in parallel.", FCDoControl->optVerbose];

			res = ParallelMap[MatrixChainJoin[#, chainHead, extraHeads, FilterRules[{opts}, Except[FCParallelize | FCVerbose]]]&,expr,
			DistributedContexts -> None, Method->"ItemsPerEvaluation" -> Ceiling[N[Length[expr]/$KernelCount]/10]];
			FCPrint[1, "MatrixChainJoin: Done applying MatrixChainJoin in parallel, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose],

			FCPrint[1,"MatrixChainJoin: Applying MatrixChainJoin.", FCDoControl->optVerbose];
			res = Map[MatrixChainJoin[#, chainHead, extraHeads, FilterRules[{opts}, Except[FCParallelize | FCVerbose]]]&,expr];
			FCPrint[1, "MatrixChainJoin: Done applying MatrixChainJoin, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose]
		];

		FCPrint[1, "MatrixChainJoin: Leaving.", FCDoControl->optVerbose];

		res
	];



MatrixChainJoin[expr_/; !MemberQ[{List,Equal},Head[expr]], chainHead_Symbol, extraHeads_List/;!OptionQ[extraHeads], OptionsPattern[]] :=
	Block[{	ex, tmp,  res, matrixObjects, matrixObjectsEval, null1, null2, holdDOT,
			optTimeConstrained, time, repRule, relevantHeads,aux, matrixHead,
			restHead, (*optMatrixProperties,*)optTranspose, optHead, optTrace, optVerbose},

		optTimeConstrained	= OptionValue[TimeConstrained];
		(*optMatrixProperties = OptionValue["MatrixProperties"];*)
		optTranspose		= OptionValue[Transpose];
		optHead				= OptionValue[Head];
		optTrace			= OptionValue[Trace];

		If[	OptionValue[FCVerbose]===False,
			optVerbose=$VeryVerbose,
			If[MatchQ[OptionValue[FCVerbose], _Integer?Positive | 0],
				optVerbose=OptionValue[FCVerbose]
			];
		];

		FCPrint[1, "MatrixChainJoin. Entering.", FCDoControl->optVerbose];
		FCPrint[3, "MatrixChainJoin: Entering with ", expr, FCDoControl->optVerbose];


		If[ OptionValue[FCI],
			ex = expr,
			ex = FCI[expr]
		];

		relevantHeads = Join[{chainHead},extraHeads];

		If[	FreeQ2[ex,relevantHeads],
			Return[ex]
		];

		FCPrint[1, "MatrixChainJoin: Isolating matrix chains.", FCDoControl->optVerbose];
		time=AbsoluteTime[];

		If[	OptionValue[Expanding],
			time=AbsoluteTime[];
			FCPrint[1, "MatrixChainJoin: Applying Expand2.", FCDoControl->optVerbose];
			ex = Expand2[ex, relevantHeads];
			FCPrint[3, "MatrixChainJoin: After Expand2: ", ex, FCDoControl->optVerbose]
		];


		If[	OptionValue[DotSimplify] && !FreeQ[ex,DOT],
			time=AbsoluteTime[];
			FCPrint[1, "MatrixChainJoin: Applying DotSimplify.", FCDoControl->optVerbose];
			tmp = FCSplit[ex, relevantHeads, Expanding->OptionValue[Expanding]];

			aux = DotSimplify[tmp[[2]],Expanding->True,FCI->True, FCJoinDOTs->OptionValue[FCJoinDOTs]];

			FCPrint[1, "MatrixChainJoin: Done applying DotSimplify, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
			FCPrint[3, "MatrixChainJoin: After DotSimplify: ", aux, FCDoControl->optVerbose];

			If[	OptionValue["ExpandNestedDOTs"],
				If[	containsNestedDOTsQ[aux,DOT],
					FCPrint[1, "MatrixChainJoin: Nested DOTs detected. Rerunning DotSimplify with Expanding set to True.", FCDoControl->optVerbose];
					time=AbsoluteTime[];
					aux = DotSimplify[aux,Expanding->True,FCI->True, FCJoinDOTs->OptionValue[FCJoinDOTs]];
					FCPrint[1, "MatrixChainJoin: Done applying DotSimplify, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
					FCPrint[3, "MatrixChainJoin: After DotSimplify: ", aux, FCDoControl->optVerbose];
				];
			];

			ex = tmp[[1]]+ aux;
		];

		If[	OptionValue[Collecting],
			time=AbsoluteTime[];
			FCPrint[1, "MatrixChainJoin: Applying Collect2.", FCDoControl->optVerbose];
			ex = Collect2[ex,relevantHeads,Factoring->OptionValue[Factoring],TimeConstrained->optTimeConstrained];
			FCPrint[1, "MatrixChainJoin: Done applying Collect2, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
			FCPrint[3, "MatrixChainJoin: After Collect2: ", ex, FCDoControl->optVerbose]
		];

		time=AbsoluteTime[];

		FCPrint[1, "MatrixChainJoin: Isolating heads.", FCDoControl->optVerbose];
		res = (Map[(restHead[SelectFree[#, relevantHeads]]*
				matrixHead[SelectNotFree[#, relevantHeads]]) &,
				ex + null1 + null2] /. {null1 | null2 -> 0} /.
			matrixHead[1] -> 1);
		res = res /. {matrixHead[x_] /; !FreeQ2[x, OptionValue[ExceptHeads]] :> x};


		FCPrint[1, "MatrixChainJoin: Done isolating heads, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
		FCPrint[3, "MatrixChainJoin: After isolating heads: ", res, FCDoControl->optVerbose];

		If[ !PossibleZeroQ[(res /. restHead|matrixHead -> Identity)-ex],
			Message[MatrixChainJoin::failmsg, "Failed to separate relevant heads."];
			Abort[]
		];

		time=AbsoluteTime[];
		FCPrint[1, "MatrixChainJoin: Removing unneeded isolations.", FCDoControl->optVerbose];

		If[	OptionValue[Isolate],
			res = res/. restHead[x_]:> Isolate[x,IsolateNames->OptionValue[IsolateNames],IsolateFast->OptionValue[IsolateFast]],
			res = res /. restHead[0]->0;
		];

		If [ !FreeQ[res/. matrixHead[__] :> 1, relevantHeads],
			Message[MatrixChainJoin::failmsg, "Failed to isolate relevant heads."];
			Abort[]
		];



		matrixObjects = Cases[res+null1+null2, matrixHead[_], Infinity]//Sort//DeleteDuplicates;




		FCPrint[3,"MatrixChainJoin: matrixObjects: ", matrixObjects , FCDoControl->optVerbose];


			matrixObjectsEval = matrixObjects/.matrixHead->Identity(*/. mhead_[a_,b_,c_]/;MemberQ[relevantHeads,mhead] :> chainHead[{mhead[a]},b,c]*);

			FCPrint[1, "MatrixChainJoin: Simplifying matrix chains.", FCDoControl->optVerbose];
			time=AbsoluteTime[];

			If[ !FreeQ2[matrixObjectsEval,{FeynArts`SumOver}],
				Message[MatrixChainJoin::sumover]
			];

			matrixObjectsEval = Map[(matrixChainJoin[#,{chainHead,optTranspose,optTrace}])&, (matrixObjectsEval/. DOT->holdDOT /. FCIndexDelta->FCIndexDeltaContract)]/.
				matrixChainJoin[z_,_] -> optHead[z] /. holdDOT->DOT /.FCIndexDeltaContract -> FCIndexDelta;

			FCPrint[1, "MatrixChainJoin: Done simplifying matrix chains, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];
			FCPrint[3, "MatrixChainJoin: matrixObjectsEval: ", matrixObjectsEval, FCDoControl->optVerbose];

			(*If[ !FreeQ2[matrixObjectsEval,{matrixChainJoin,holdDOT}],
				Message[MatrixChainJoin::failmsg,"Evaluation of isolated objects failed."];
				Abort[]
			];*)



			FCPrint[1, "MatrixChainJoin: Inserting matrix objects back.", FCDoControl->optVerbose];
			time=AbsoluteTime[];
			repRule = Thread[Rule[matrixObjects,matrixObjectsEval]];
			FCPrint[3,"MatrixChainJoin: repRule: ",repRule , FCDoControl->optVerbose];
			res =  (res/. Dispatch[repRule]) /. restHead->Identity;
			FCPrint[1, "MatrixChainJoin: Done inserting matrix objects back, timing: ", N[AbsoluteTime[] - time, 4], FCDoControl->optVerbose];

		If[ OptionValue[FCE],
			res = FCE[res]
		];

		FCPrint[1, "MatrixChainJoin: Leaving.", FCDoControl->optVerbose];
		FCPrint[3, "MatrixChainJoin: Leaving with ", res, FCDoControl->optVerbose];



		res

];

containsNestedDOTsQ[expr_, dot_: DOT]:=
	Block[{chk,holdDOT2,holdDOT3,null1,null2},
		chk = Cases[(expr /. dot->holdDOT2) + null1 + null2, holdDOT2[__],Infinity];
		!FreeQ[holdDOT3@@@chk,holdDOT2]
	];

(*
(* sbar_i A_ij*)
matrixChainJoin[rest_. DiracChain[spinor_Spinor, i_DiracIndex] DiracChain[chain_, i_DiracIndex, j_]]:=
	diracChainEval[rest DiracChain[chain,spinor,j]];

(* ... A_ij s_j *)
diracChainEval[rest_. DiracChain[chain_, i:(_DiracIndex|_ExplicitDiracIndex|_Spinor), j_DiracIndex] DiracChain[j_DiracIndex, spinor_Spinor]]:=
	diracChainEval[rest DiracChain[chain,i,spinor]];
*)
(* sbar_i A_ij s'_j *)

(*
matrixChainJoin[rest_. head_[chain_, spinor1_Spinor, spinor2_Spinor], relevantHeads_]:=
	holdDOT[spinor1,chain,spinor2] matrixChainJoin[rest];
*)


(* (sbar.A)_i (B.s')_i -> sbar.A.B.s' *)
(*
diracChainEval[rest_. * matrixHead[spinor1_Spinor, i_DiracIndex] DiracChain[i_DiracIndex, spinor2_Spinor]]:=
	holdDOT[spinor1,spinor2] diracChainEval[rest];
*)

(* A_ii -> Tr(A) *)

matrixChainJoin[rest_. * chainHead_[chain_List,i_,i_], props:{chainHead_, _,  traceHead_}]:=
	matrixChainJoin[traceHead[chain] rest, props];

(*
(* A_*i* d_ij *)
matrixChainJoin[rest_. * chainHead_[a__,i_,b___] FCIndexDelta[i_,j_], props:{chainHead_, _, _}]:=
	matrixChainJoin[rest chainHead[a,j,b], props];
*)

(*
	Matrix properties become relevant when one cannot rebuild the chain
	by simply connecting neighboring indices
*)


(*chainHead[{mhead[a]},b,c];
*)

(* A_ij B_jk -> (A.B)_ik *)
matrixChainJoin[rest_. * chainHead_[chain1_List,i_,j_] chainHead_[chain2_List, j_,k_], props:{chainHead_, _, _}]:=
	matrixChainJoin[rest chainHead[Join[chain1,chain2],i,k], props]/; FreeQ[{chain1,chain2},chainHead];


(* A_ij B_kj -> A_ij B^T_jk *)
matrixChainJoin[rest_. * chainHead_[chain1_List,i_,j_] chainHead_[chain2_List, k_,j_], props:{chainHead_, T_, _}]:=
	matrixChainJoin[rest chainHead[Join[chain1,{T[Reverse[chain2]]}],i,k], props]/; FreeQ[{chain1,chain2},chainHead];

(* A_ij B_ik ->  B^T_ki A_ij *)
matrixChainJoin[rest_. * chainHead_[chain1_List,i_,j_] chainHead_[chain2_List, i_,k_], props:{chainHead_,  T_, _}]:=
	matrixChainJoin[rest chainHead[Join[{T[Reverse[chain2]]},chain1],k,j], props]/; FreeQ[{chain1,chain2},chainHead];

(* A_ij^2  ->  A^T_ji A_ij *)
matrixChainJoin[rest_. * chainHead_[chain_List,i_,j_]^2, props:{chainHead_,  T_, traceHead_}]:=
	matrixChainJoin[rest traceHead[Join[{T[Reverse[chain]]},chain]], props]/; i=!=j && FreeQ[chain,chainHead];


FCPrint[1,"MatrixChainJoin.m loaded"];
End[]

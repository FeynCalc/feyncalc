(* ::Package:: *)

(* ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ *)

(* :Title: MomentumExpand													*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2026 Rolf Mertig
	Copyright (C) 1997-2026 Frederik Orellana
	Copyright (C) 2014-2026 Vladyslav Shtabovenko
*)

(* :Summary: Expands momenta.												*)

(* ------------------------------------------------------------------------ *)


MomentumExpand::usage =
"MomentumExpand[expr] expands Momentum[a+b+ ...] in expr into Momentum[a] +
Momentum[b] + ....";

MomentumExpand::failmsg =
"Error! MomentumExpand has encountered a fatal problem and must abort the computation. \
The problem reads: `1`";

(* ------------------------------------------------------------------------ *)

Begin["`Package`"]
End[]

Begin["`MomentumExpand`Private`"];
pair::usage="";
noexpand::usage="";

Options[MomentumExpand] = {
	FCVerbose	-> False,
	Momentum 	-> All
};

(*Fast mode*)
MomentumExpand[(head:(Momentum|CartesianMomentum|TemporalMomentum))[args__], OptionsPattern[]]:=
	(momSplit[head, OptionValue[Momentum]][args] /. head-> expandVec[head] /. linearizeVec -> head /. noexpand -> Identity);


MomentumExpand[expr_List, opts:OptionsPattern[]] :=
	MomentumExpand[#, opts]&/@expr;

(*Normal mode*)
MomentumExpand[expr_/;!MemberQ[{Momentum,CartesianMomentum,TemporalMomentum,List},Head[expr]], OptionsPattern[]] :=
	Block[{aux,res,hold1,hold2,listOrig,listEval,repRule,optMomentum,optVerbose},

		optMomentum = OptionValue[Momentum];

		If [OptionValue[FCVerbose]===False,
			optVerbose=$VeryVerbose,
			If[MatchQ[OptionValue[FCVerbose], _Integer],
				optVerbose=OptionValue[FCVerbose]
			];
		];

		FCPrint[1, "MomentumExpand: Entering.", FCDoControl->optVerbose];
		FCPrint[3, "MomentumExpand: Entering with: ", expr, FCDoControl->optVerbose];

		aux = expr /. hd:(Spinor|FeynAmpDenominator|PropagatorDenominator) :> hold1[hd] /.
			hd:(Pair|CartesianPair|TemporalPair) :> hold2[hd];

		FCPrint[3, "MomentumExpand: After applying holds: ", aux, FCDoControl->optVerbose];

		If[	!FreeQ[aux, Momentum],
			aux = momExpand[aux,Momentum,optMomentum];
			If[	!FreeQ2[aux,{expandVec,linearizeVec,noexpand}],
				Message[MomentumExpand::failmsg, "Something went wrong during the expansion of 4-momenta."];
				Abort[]
			];
			FCPrint[3, "MomentumExpand: After momExpand for Momentum: ", aux, FCDoControl->optVerbose];
		];

		If[	!FreeQ[aux, CartesianMomentum],
			aux = momExpand[aux,CartesianMomentum,optMomentum];
			If[	!FreeQ2[aux,{expandVec,linearizeVec,noexpand}],
				Message[MomentumExpand::failmsg, "Something went wrong during the expansion of 3-momenta."];
				Abort[]
			]
		];

		If[	!FreeQ[aux, TemporalMomentum],
			aux = momExpand[aux,TemporalMomentum,optMomentum];
			If[	!FreeQ2[aux,{expandVec,linearizeVec,noexpand}],
				Message[MomentumExpand::failmsg, "Something went wrong during the expansion of 0th momentum components."];
				Abort[]
			]
		];

		If[	!FreeQ[aux, LightConePerpendicularComponent],
			aux = momExpand[aux,LightConePerpendicularComponent,All];
			If[	!FreeQ2[aux,{expandVec,linearizeVec,noexpand}],
				Message[MomentumExpand::failmsg, "Something went wrong during the expansion of light-cone perpendicular components."];
				Abort[]
			]
		];

		res = aux /. hold2 -> Identity /. hold1 -> Identity;


		FCPrint[1, "MomentumExpand: Leaving.", FCDoControl->optVerbose];
		FCPrint[3, "MomentumExpand Leaving with: ", res, FCDoControl->optVerbose];


		res

	];

momExpand[ex_, head_, optMomentum_]:=
	Block[{listOrig,listEval,repRule},
		listOrig = Cases2[ex,head];
		listEval = listOrig/. head -> momSplit[head, optMomentum] /. head -> expandVec[head] /. linearizeVec -> head /. noexpand -> Identity;
		(*this fixes issues with patterns *)
		repRule = Thread[Rule[Verbatim/@listOrig,listEval]];
		(ex /. Dispatch[repRule])
	];

hold[]:=Sequence[];

momSplit[head_, All][a__]:=
	head[a];

momSplit[head_, moms_List][a_,dim___]:=
	Function[{x, y}, head[noexpand[x]+y, dim]] @@ FCSplit[a, moms];


(*
	Since the following functions cannot be normally assigned downvalues, they
	are safe for memoization. But we should not memoize patterns!
*)
expandVec[head_][y_,dim___] /; FCPatternFreeQ[{head,y,dim}] :=
      expandVec[head][y,dim] =
      Distribute[linearizeVec[Expand[ExpandAll[y], head], hold[dim]]] /. hold->Sequence;

expandVec[head_][y_,dim___] /; !FCPatternFreeQ[{head,y,dim}] :=
      Distribute[linearizeVec[Expand[ExpandAll[y], head], hold[dim]]] /. hold->Sequence;

linearizeVec[n_?NumberQ z_, dim___] :=
	n linearizeVec[z, dim];




FCPrint[1,"MomentumExpand.m loaded."];
End[]

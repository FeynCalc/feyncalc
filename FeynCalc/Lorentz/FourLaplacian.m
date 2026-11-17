(* ::Package:: *)

(* ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ *)

(* :Title: Four Laplacian													*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2026 Rolf Mertig
	Copyright (C) 1997-2026 Frederik Orellana
	Copyright (C) 2014-2026 Vladyslav Shtabovenko
*)

(* :Summary: Laplace operator												*)

(* ------------------------------------------------------------------------ *)

FourLaplacian::usage =
"FourLaplacian[exp, p, q] is $\\frac{\\partial}{\\partial p_{\\mu }}
\\frac{\\partial}{\\partial q_{\\mu }}$ applied to exp.";

Begin["`Package`"]
End[]

Begin["`FourLaplacian`Private`"]

xxx::usage="";

Options[FourLaplacian] = {
	Dimension -> D
};

FourLaplacian[x_, i_, j_, opt:OptionsPattern[]] :=
	FourLaplacian[x,
		If[Head[i] === Momentum, i, Momentum[i, OptionValue[Dimension]]],
		If[Head[j] === Momentum, j, Momentum[j, OptionValue[Dimension]]], opt] /;
	(Head[i] =!= Momentum) || (Head[j] =!= Momentum);


FourLaplacian[x_, i_Momentum, j_Momentum, OptionsPattern[]] :=
	FourDivergence[ChangeDimension[FCI[x], OptionValue[Dimension]],
		Pair[i, LorentzIndex[xxx,  OptionValue[Dimension]]],
		Pair[j, LorentzIndex[xxx,  OptionValue[Dimension]]]];

FCPrint[1,"FourLaplacian.m loaded."];
End[]

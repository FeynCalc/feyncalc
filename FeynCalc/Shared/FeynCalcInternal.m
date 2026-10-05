(* ::Package:: *)

(* ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ *)

(* :Title: FeynCalcInternal													*)

(*
	This software is covered by the GNU General Public License 3.
	Copyright (C) 1990-2026 Rolf Mertig
	Copyright (C) 1997-2026 Frederik Orellana
	Copyright (C) 2014-2026 Vladyslav Shtabovenko
*)

(* :Summary:	Changes certain objects ("Symbols") into the FeynCalc
				internal representation 									*)

(* ------------------------------------------------------------------------ *)

FCI::usage=
"FCI[exp] translates exp into the internal FeynCalc (datatype-)representation.

FCI is equivalent to FeynCalcInternal.";

FeynCalcInternal::usage=
"FeynCalcInternal[exp] translates exp into the internal FeynCalc (abstract
data-type) representation.";

(* ------------------------------------------------------------------------ *)

Begin["`Package`"];
End[]

Begin["`FeynCalcInternal`Private`"];

sfadim::usage="";
cfadim::usage="";
fadim::usage="";
repeated::usage="";
dchntmp::usage="";
pchntmp::usage="";
cfadEtaSign::usage="";
gfadEtaSign::usage="";
sfadEtaSign::usage="";
head::usage="";

tmp1::usage="";
tmp2::usage="";
holdDOT::usage="";


fciRules = {
	SpinorU 			:> tospinor,
	SpinorUBar			:> tospinor,
	SpinorV				:> tospinorv,
	SpinorVBar			:> tospinorv,

	SpinorUD 			:> tospinorD,
	SpinorUBarD			:> tospinorD,
	SpinorVD			:> tospinorvD,
	SpinorVBarD			:> tospinorvD,

	SUNF 				:> tosunf,
	MetricTensor 		:> metricT,
	DiracMatrix		  	:> diracM,
	DiracSlash			:> diracS,
	DIDelta				:> didelta,
	PIDelta				:> pidelta,
	FourVector			:> fourV,

	SD					:> sdeltacont,
	SDF					:> sfdeltacont,
	SUNDelta			:> sdeltacont,
	SUNFDelta			:> sfdeltacont,
	SUND				:> tosund,
	SUNDeltaContract	:> sdeltacontr,
	SUNFDeltaContract	:> sfdeltacontr,
	SUNT 				:> sunTint,
	SUNTF 				:> sunTFint,

	SFAD 				:> sfadint,
	FAD 				:> fadint,
	GFAD 				:> gfadint,
	CFAD 				:> cfadint,

	FVD 				:> fvd,
	FVE 				:> fve,
	FV 					:> fv,

	DCHN 				:> dchn,
	PCHN 				:> pchn,

	LeviCivita 			:> levicivita,
	LC 					:> lc,
	LCD 				:> lcd,

	MT 					:> mt,
	MTD 				:> mtd,
	MTE 				:> mte,

	GA 					:> ga,
	GAD 				:> gad,
	GAE 				:> gae,
	GS 					:> gs,
	GSD 				:> gsd,
	GSE 				:> gse,

	SP 					:> sp,
	SPD 				:> spd,
	SPE				 	:> spe,


	Hold[SP]			:> spHold,
	Hold[SPD]			:> spdHold,
	Hold[SPE]		 	:> speHold,

	TC 					:> tc,
	CV 					:> cv,
	CVD 				:> cvd,
	CVE 				:> cve,

	KD					:> kd,
	KDD 				:> kdd,
	KDE 				:> kde,

	CSP 				:> csp,
	CSPD 				:> cspd,
	CSPE 				:> cspe,

	Hold[CSP]			:> cspHold,
	Hold[CSPD]			:> cspdHold,
	Hold[CSPE]		 	:> cspeHold,

	CLC 				:> clc,
	CLCD 				:> clcd,

	TGA 				:> tga,
	CGA 				:> cga,
	CGAD 				:> cgad,
	CGAE 				:> cgae,

	CGS 				:> cgs,
	CGSD 				:> cgsd,
	CGSE 				:> cgse,

	SI 					:> si,
	SID 				:> sid,
	SIE 				:> sie,

	SIS 				:> sis,
	SISD				:> sisd,
	SISE 				:> sise,

	CSI 				:> csi,
	CSID 				:> csid,
	CSIE 				:> csie,

	CSIS 				:> csis,
	CSISD 				:> csisd,
	CSISE 				:> csise,

	LCPP 				:> lcpp,

	GSLP 				:> gslp,
	GSLN 				:> gsln,
	GSLR 				:> gslr,
	GSLPD 				:> gslpd,
	GSLND 				:> gslnd,
	GSLRD 				:> gslrd,

	GALP 				:> galp,
	GALN 				:> galn,
	GALR 				:> galr,
	GALPD				:> galpd,
	GALND 				:> galnd,
	GALRD 				:> galrd,

	FVLP 				:> fvlp,
	FVLN 				:> fvln,
	FVLR 				:> fvlr,
	FVLPD 				:> fvlpd,
	FVLND 				:> fvlnd,
	FVLRD 				:> fvlrd,


	MTLP 				:> mtlp,
	MTLN 				:> mtln,
	MTLR 				:> mtlr,
	MTLPD 				:> mtlpd,
	MTLND 				:> mtlnd,
	MTLRD 				:> mtlrd,


	SPLP 				:> splp,
	SPLN 				:> spln,
	SPLR 				:> splr,
	SPLPD 				:> splpd,
	SPLND			 	:> splnd,
	SPLRD 				:> splrd
};

fciHeads = First/@fciRules;


rules =  Join[
	{
		LC[a___][b___]			:> lcl[{a},{b}],
		LCD[a___][b___]			:> lcdl[{a},{b}],
		CLC[a___][b___]			:> clcl[{a},{b}],
		CLCD[a___][b___] 		:> clcdl[{a},{b}],
		LeviCivita[a___][b___]	:> levicivital[{a},{b}]
	},
	fciRules,
	{ScalarProduct :> scalarP},
	{Dot -> DOT},
	{ChiralityProjector[1] :> DiracGamma[6]},
	{ChiralityProjector[-1] :> DiracGamma[7]}
];

reversedRules = Dispatch[Map[Reverse, rules]];

rules = Dispatch[rules];

relevantSymbols = Alternatives@@(Join[{LC,LCD,CLC,CLCD,LeviCivita},fciHeads,{ScalarProduct,ChiralityProjector}])

FCI = FeynCalcInternal;

Options[FeynCalcInternal] = {
	FCVerbose 			-> False,
	FinalSubstitutions	-> {},
	MaxIterations		-> 20
};

SetAttributes[FeynCalcInternal, HoldFirst];

FeynCalcInternal[expr_, OptionsPattern[]] :=
	Block[{ex, finalRules, optFinalSubstitutions, optVerbose, res},

		If [OptionValue[FCVerbose]===False,
				optVerbose=$VeryVerbose,
				If[MatchQ[OptionValue[FCVerbose], _Integer],
					optVerbose=OptionValue[FCVerbose]
				];
		];

		optFinalSubstitutions = OptionValue[FinalSubstitutions];

		(* to avoid multiple evaluations of expr because of HoldFirst *)
		ex = expr;

		FCPrint[1,"FeynCalcInternal: Entering.", FCDoControl->optVerbose];
		FCPrint[3,"FeynCalcInternal: Entering with: ", ex, FCDoControl->optVerbose];

		finalRules = rules;

		If[	optFinalSubstitutions =!={},
				finalRules = Dispatch[Join[Normal[finalRules],optFinalSubstitutions]]
		];

		If[	FreeQ[ex, relevantSymbols],
			Return[ex]
		];

		res =  ReplaceRepeated[ex, finalRules, MaxIterations -> OptionValue[MaxIterations]];

		res = res /. reversedRules;

		FCPrint[1,"FeynCalcInternal: Leaving.", FCDoControl->optVerbose];
		FCPrint[3,"FeynCalcInternal: Leaving with: ", res, FCDoControl->optVerbose];

		res
	];

sdeltacont[a_, b_] :=
	SUNDelta[SUNIndex[a], SUNIndex[b]];

sfdeltacont[a_, b_] :=
	SUNFDelta[SUNFIndex[a], SUNFIndex[b]];

tosund[a_,b_,c_] :=
	SUND[SUNIndex[a], SUNIndex[b], SUNIndex[c]];

sdeltacontr[a_, b_] :=
	SUNDeltaContract[SUNIndex[a], SUNIndex[b]];

sfdeltacontr[a_, b_] :=
	SUNFDeltaContract[SUNFIndex[a], SUNFIndex[b]];

metricT[x_, y_,op_:{} ] :=
	Pair[LorentzIndex[x,Dimension/.op/.Options[MetricTensor] ],
		LorentzIndex[y,Dimension/.op/.Options[MetricTensor] ]];

metricT[a_ b_, opt___] :=
	metricT[a, b, opt];

metricT[a_^2 , opt___] :=
	metricT[a, a, opt];

metricT[x__] :=
	(metricT@@({x} /. LorentzIndex[z_,___] :> z));

metricT[x_, x_,op_:{}] :=
	(Dimension/.op/.Options[MetricTensor]);

didelta[i_,j_]:=
	DiracIndexDelta[DiracIndex[i],DiracIndex[j]];

pidelta[i_,j_]:=
	PauliIndexDelta[PauliIndex[i],PauliIndex[j]];

Options[diracM] = {Dimension -> 4, FCI -> True};

lcpp[x_,n_,nb_]:=
	LightConePerpendicularComponent[x,Momentum[n],Momentum[nb]];

diracM[n_?NumberQ y:Except[_?OptionQ], opts:OptionsPattern[]] :=
	n diracM[y,opts];
diracM[x_,y:Except[_?OptionQ], opts:OptionsPattern[]] :=
	DOT[diracM[x,opts],diracM[y,opts]];
diracM[x_,y:Except[_?OptionQ]..,opts:OptionsPattern[]] :=
	diracM[DOT[x,y],opts];
diracM[x_ y_Plus,opts:OptionsPattern[]] :=
	diracM[Expand[x y],opts];
diracM[x_Plus,opts:OptionsPattern[]] :=
	diracM[#,opts]& /@ x;
diracM[DOT[x_,y__],opts:OptionsPattern[]] :=
	diracM[#,opts]& /@ DOT[x,y];
diracM[5, OptionsPattern[]] :=
	DiracGamma[5]/; OptionValue[Dimension]===4;
diracM[6, OptionsPattern[]] :=
	DiracGamma[6]/; OptionValue[Dimension]===4;
diracM[7, OptionsPattern[]] :=
	DiracGamma[7]/; OptionValue[Dimension]===4;
diracM["+", OptionsPattern[]] :=
	DiracGamma[6]/; OptionValue[Dimension]===4;
diracM["-", OptionsPattern[]] :=
	DiracGamma[7]/; OptionValue[Dimension]===4;
diracM[x:Except[5|6|7], OptionsPattern[]] :=
	DiracGamma[LorentzIndex[x, OptionValue[Dimension]],
	OptionValue[Dimension]]/;(Head[x]=!=DOT && !StringQ[x]);

Options[diracS] = {Dimension -> 4, FCI -> True};

ndot[]=1;
ndot[a___,ndot[b__],c___] :=
	ndot[a,b,c];
ndot[a___,b_Integer,c___] :=
	b ndot[a,c];
ndot[a___,b_Integer x_,c___]:=
	b ndot[a,x,c];
diracS[x_,y:Except[_?OptionQ].., opts:OptionsPattern[]]:=
	diracS[ndot[x,y],opts];
diracS[x:Except[_?OptionQ].., opts:OptionsPattern[]]:=
	(diracS@@({x,opts}/.DOT->ndot) )/;!FreeQ[{x},DOT];
diracS[n_Integer x_ndot, opts:OptionsPattern[]]:=
	n diracS[x,opts];
diracS[x_ndot,opts:OptionsPattern[]] := Expand[ (diracS[#,opts]& /@ x) ]/.ndot->DOT;
(*   pull out a common numerical factor *)
diracS[x_, OptionsPattern[]] :=
	Block[{dtemp,dix,eins,numf,resd},
		dix = Factor2[ eins Expand[x]];
		numf = NumericalFactor[dix];
		resd = numf DiracGamma[ Momentum[Cancel[(dix/.eins->1)/numf],
					OptionValue[Dimension]],
					OptionValue[Dimension]]

	]/;((Head[x]=!=DOT)&&(Head[x]=!=ndot));

Options[fourV] = {Dimension -> 4, FCI -> True};
(*   pull out a common numerical factor *)

fourV[x_,y_, OptionsPattern[]]:=
	Block[{nx,numfa,one},
		nx = Factor2[one x];
		numfa = NumericalFactor[nx];
		(numfa Pair[LorentzIndex[y,OptionValue[Dimension]],
		Momentum[Cancel[nx/numfa]/.one->1, OptionValue[Dimension]]])
	]/; !FreeQ[x, Plus];

fourV[x_, y_, OptionsPattern[]] :=
	Pair[LorentzIndex[y,OptionValue[Dimension]],
	Momentum[x,OptionValue[Dimension]]]/; FreeQ[x, Plus];

dirIndex[a_Spinor]:=
	a;

dirIndex[a_]/;Head[a]=!=Spinor:=
	DiracIndex[a/.DiracIndex->Identity];

dchn[a: (_Spinor | _SpinorUBar | _SpinorVBar),b_]:=
	(
	dchntmp=FCI[{a,b}];
	DiracChain[dchntmp[[1]],dirIndex[dchntmp[[2]]]]
	)/; !MemberQ[{Spinor,SpinorU,SpinorV,SpinorUBar,SpinorVBar},Head[b]];


dchn[a_,b : (_Spinor | _SpinorU | _SpinorV)]:=
	(
	dchntmp=FCI[{a,b}];
	DiracChain[dirIndex[dchntmp[[1]]],dchntmp[[2]]]
	)/; !MemberQ[{Spinor,SpinorU,SpinorV,SpinorUBar,SpinorVBar},Head[a]];

dchn[a : (_Spinor | _SpinorUBar | _SpinorVBar), b : (_Spinor | _SpinorU | _SpinorV)]:=
	(
	dchntmp=FCI[{a,b}];
	DiracChain[dchntmp[[1]],dchntmp[[2]]]
	);


dchn[a_,b_,c_]:=
	(
	dchntmp=FCI[{a,b,c}];
	DiracChain[dchntmp[[1]],dirIndex[dchntmp[[2]]],dirIndex[dchntmp[[3]]]]
	);


paIndex[a: (_PauliXi | _PauliEta | _PauliEtaC)]:=
	a;

paIndex[a_]:=
	PauliIndex[a/.PauliIndex->Identity]/;!MemberQ[Head[a],{PauliXi,PauliEta}]

pchn[a: (_PauliXi | _PauliEta | _PauliEtaC),b_]:=
	(
	pchntmp=FCI[{a,b}];
	PauliChain[pchntmp[[1]],paIndex[pchntmp[[2]]]]
	)/; !MemberQ[{PauliXi,PauliEta,PauliEtaC},Head[b]];


pchn[a_,b : (_PauliXi | _PauliEta | _PauliEtaC)]:=
	(
	pchntmp=FCI[{a,b}];
	PauliChain[paIndex[pchntmp[[1]]],pchntmp[[2]]]
	)/; !MemberQ[{PauliXi,PauliEta,PauliEtaC},Head[a]];

pchn[a : (_PauliXi | _PauliEta | _PauliEtaC), b : (_PauliXi | _PauliEta | _PauliEtaC)]:=
	(
	pchntmp=FCI[{a,b}];
	PauliChain[pchntmp[[1]],pchntmp[[2]]]
	);


pchn[a_,b_,c_]:=
	(
	pchntmp=FCI[{a,b,c}];
	PauliChain[pchntmp[[1]],paIndex[pchntmp[[2]]],paIndex[pchntmp[[3]]]]
	);

sunTint[x__] :=
	sunT[x] /. sunT -> SUNT;

sunT[b_]  := sunT[SUNIndex[b]] /;
	FreeQ2[b, {SUNIndex,ExplicitSUNIndex}] && FreeQ[b, Pattern] && !IntegerQ[b];

sunT[b_?NumberQ]  := sunT[ExplicitSUNIndex[b]];

SetAttributes[setdel, HoldRest];

setdel[x_, y_] :=
	SetDelayed[x, y];

setdel[HoldPattern[sunT[dottt[x__]]] /. dottt -> DOT, DOT@@( sunT/@{x})];
setdel[HoldPattern[sunT[sunind[dottt[x__]]]] /. dottt -> DOT /. sunind ->
	SUNIndex, DOT@@( sunT/@{x})];

sunT[a_, y__] :=
	Apply[DOT, sunT /@ {a, y}];

sunTFint[{a__},b_,c_] :=
	SUNTF[Map[SUNIndex, ({a} /. SUNIndex -> Identity)],
	SUNFIndex@(b /. SUNFIndex -> Identity),
	SUNFIndex@(c /. SUNFIndex -> Identity)];

scalarP[a_ b_, opt:OptionsPattern[ScalarProduct]] :=
	scalarP[a, b, opt];
scalarP[a_^2 , opt:OptionsPattern[ScalarProduct]] :=
	scalarP[a, a, opt];

scalarP[ x_, y_,opt:OptionsPattern[ScalarProduct]] :=
	If[FreeQ[x, Momentum] || FreeQ[y, Momentum],
		Pair[ Momentum[x, OptionValue[ScalarProduct,{opt},Dimension]],
		Momentum[y,	OptionValue[ScalarProduct,{opt},Dimension]]],
		Pair[x, y]
	];

scalarP[ x_, y_,opt___BlankNullSequence] :=
	If[(FreeQ[x, Momentum]) || FreeQ[y, Momentum],
		Pair[ Momentum[x,opt], Momentum[y,opt] ],
		Pair[x, y]
	];

cfadint[a___, b_, opts:OptionsPattern[]] :=
	(
	cfadint[Sequence@@(head [a,b] //. head[x___, y_, z___]/; Head[y]=!=List :> head[x,{y,0},z]),opts]
	)/;!MatchQ[{a,b},{__List}] && !OptionQ[b];

cfadint[a___List, b_List/; !OptionQ[b], opts:OptionsPattern[]] :=
	(
	cfadim = OptionValue[CFAD,{opts},Dimension];
	cfadEtaSign = OptionValue[CFAD,{opts},EtaSign];
	cfadint2 @@ Map[#&, {a,b}]
	);

gfadint[a___, b_, opts:OptionsPattern[]] :=
	(
	gfadEtaSign = OptionValue[GFAD,{opts},EtaSign];
	gfadint[Sequence@@(head [a,b] //. head[x___, y_, z___]/; Head[y]=!=List :> head[x,{{y,gfadEtaSign},1},z]),opts]
	)/;!MatchQ[{a,b},{__List}] && !OptionQ[b];

gfadint[a___List, b_List/; !OptionQ[b], opts:OptionsPattern[]] :=
	(
	gfadEtaSign = OptionValue[GFAD,{opts},EtaSign];
	FeynAmpDenominator @@ Map[gpropp, FCI[{a,b}]]
	);

sfadint[a___, b_, opts:OptionsPattern[]] :=
	(
	sfadint[Sequence@@(head [a,b] //. head[x___, y_, z___]/; Head[y]=!=List :> head[x,{y,0},z]),opts]
	)/;!MatchQ[{a,b},{__List}] && !OptionQ[b];

sfadint[a___List, b_List/; !OptionQ[b], opts:OptionsPattern[]] :=
	(
	sfadim = OptionValue[SFAD,{opts},Dimension];
	sfadEtaSign = OptionValue[SFAD,{opts},EtaSign];
	sfadint2 @@ Map[#&, {a,b}]
	);

gpropp[{ex_, n_:1}]:=
	GenericPropagatorDenominator[ex, {n, gfadEtaSign}];

gpropp[{{ex_}, n_:1}]:=
	GenericPropagatorDenominator[ex, {n, gfadEtaSign}];

gpropp[{{ex_, s_}, n_:1}]:=
	GenericPropagatorDenominator[ex, {n,s}];

fadint[a__, opts:OptionsPattern[]] :=
	(fadim = OptionValue[FAD,{opts},Dimension];
	fadint2 @@ Map[Flatten[{#}]&, {a}]);

fadint2[b__List] :=
	FeynAmpDenominator @@ Map[propp, {b}/.Repeated->repeated];

cfadint2[b__List] :=
	FeynAmpDenominator @@ Map[cpropp[#,cfadim,cfadEtaSign]&, {b}/. Repeated->repeated];

sfadint2[b__List] :=
	FeynAmpDenominator @@ Map[spropp[#,sfadim,sfadEtaSign]&, {b}/. Repeated->repeated];

propp[{x_}]:=
	PropagatorDenominator[MomentumExpand[Momentum[x, fadim]],0];

(* Pattern matching related *)
propp[{repeated[{x_, m_}]}]:=
	Repeated[PropagatorDenominator[MomentumExpand[Momentum[x, fadim]], m]];

propp[{x_, m_}]:=
	PropagatorDenominator[MomentumExpand[Momentum[x, fadim]],
	m];


cproppMomPart[{ex1_,ex2_}, dim_]:=
	{MomentumExpand[CartesianMomentum[ex1, dim]], If[FreeQ[ex2, CartesianMomentum], ex2, MomentumExpand[ex2]]};

cproppMomPart[ex_/;Head[ex]=!=List, dim_]:=
	{MomentumExpand[CartesianMomentum[ex, dim]],0};


cproppMassPart[{m2_, etasign_}, _]:=
	{m2,etasign};

(*If the sign of I*eta is not specified, we take the default option! *)
cproppMassPart[m2_/;Head[m2]=!=List, etaOpt_]:=
	{m2, etaOpt};

cproppMassPart[{m2_/;Head[m2]=!=List}, etaOpt_]:=
	{m2, etaOpt};


cpropp[{a_}, dim_, etaOpt_]:=
	cpropp[{a,  0 , 1}, dim, etaOpt];

cpropp[{a_,  b_ , n_:1}, dim_, etaOpt_]:=
	(
	tmp1= cproppMomPart[a/. DOT->holdDOT /. holdDOT[x_,y_]:> CartesianPair[CartesianMomentum[x,dim],CartesianMomentum[y,dim]],dim];
	tmp2= cproppMassPart[b, etaOpt];
	CartesianPropagatorDenominator[tmp1[[1]], tmp1[[2]], tmp2[[1]],{n, tmp2[[2]]}]
	);


sproppMomPart[{ex1_,ex2_}, dim_]:=
	{MomentumExpand[Momentum[ex1, dim]], If[FreeQ[ex2, Momentum], ex2, MomentumExpand[ex2]]};

sproppMomPart[ex_/;Head[ex]=!=List, dim_]:=
	{MomentumExpand[Momentum[ex, dim]],0};

(*Notice that m^2 has the minus sign by default!*)
sproppMassPart[{m2_, etasign_}, _]:=
	{-m2,etasign};

(*If the sign of I*eta is not specified, we take the default option! *)
sproppMassPart[m2_/;Head[m2]=!=List, etaOpt_]:=
	{-m2, etaOpt};

sproppMassPart[{m2_/;Head[m2]=!=List}, etaOpt_]:=
	{-m2, etaOpt};


spropp[{a_}, dim_, etaOpt_]:=
	spropp[{a,  0 , 1}, dim, etaOpt];

spropp[{a_,  b_ , n_:1}, dim_, etaOpt_]:=
	(
	tmp1= sproppMomPart[a/. DOT->holdDOT /. holdDOT[x_,y_]:> Pair[Momentum[x,dim],Momentum[y,dim]],dim];
	tmp2= sproppMassPart[b, etaOpt];
	StandardPropagatorDenominator[tmp1[[1]], tmp1[[2]], tmp2[[1]],{n, tmp2[[2]]}]
	);



sp[a_,b_] :=
	Pair[Momentum[a], Momentum[b]];
spd[a_,b_] :=
	Pair[Momentum[a, D], Momentum[b,D]];
spe[a_,b_] :=
	Pair[Momentum[a, D-4], Momentum[b,D-4]];

spHold[a_,b_] :=
	Hold[Pair][Momentum[a], Momentum[b]];
spdHold[a_,b_] :=
	Hold[Pair][Momentum[a, D], Momentum[b,D]];
speHold[a_,b_] :=
	Hold[Pair][Momentum[a, D-4], Momentum[b,D-4]];

spHold[a_] :=
	Hold[Pair][Momentum[a], Momentum[a]];
spdHold[a_] :=
	Hold[Pair][Momentum[a, D], Momentum[a,D]];
speHold[a_] :=
	Hold[Pair][Momentum[a, D-4], Momentum[a,D-4]];


csp[a_,b_] :=
	CartesianPair[CartesianMomentum[a], CartesianMomentum[b]];
cspd[a_,b_] :=
	CartesianPair[CartesianMomentum[a, D-1], CartesianMomentum[b,D-1]];
cspe[a_,b_] :=
	CartesianPair[CartesianMomentum[a, D-4], CartesianMomentum[b,D-4]];

cspHold[a_,b_] :=
	Hold[CartesianPair][CartesianMomentum[a], CartesianMomentum[b]];
cspdHold[a_,b_] :=
	Hold[CartesianPair][CartesianMomentum[a, D-1], CartesianMomentum[b,D-1]];
cspeHold[a_,b_] :=
	Hold[CartesianPair][CartesianMomentum[a, D-4], CartesianMomentum[b,D-4]];


cspHold[a_] :=
	Hold[CartesianPair][CartesianMomentum[a], CartesianMomentum[a]];
cspdHold[a_] :=
	Hold[CartesianPair][CartesianMomentum[a, D-1], CartesianMomentum[a,D-1]];
cspeHold[a_] :=
	Hold[CartesianPair][CartesianMomentum[a, D-4], CartesianMomentum[a,D-4]];

fvd[a_,b_] :=
	Pair[Momentum[a, D], LorentzIndex[b,D]];
fve[a_,b_] :=
	Pair[Momentum[a, D-4], LorentzIndex[b,D-4]];
fv[a_,b_] :=
	Pair[Momentum[a], LorentzIndex[b]];

tc[a_]:=
	TemporalPair[TemporalMomentum[a],ExplicitLorentzIndex[0]];
cvd[a_,b_] :=
	CartesianPair[CartesianMomentum[a, D-1], CartesianIndex[b, D-1]];
cve[a_,b_] :=
	CartesianPair[CartesianMomentum[a, D-4], CartesianIndex[b,D-4]];
cv[a_,b_] :=
	CartesianPair[CartesianMomentum[a], CartesianIndex[b]];


mt[a_,b_] :=
	Pair[LorentzIndex[a], LorentzIndex[b]];
mtd[a_,b_] :=
	Pair[LorentzIndex[a, D], LorentzIndex[b, D]];
mte[a_,b_] :=
	Pair[LorentzIndex[a, D-4], LorentzIndex[b, D-4]];

kd[a_,b_] :=
	CartesianPair[CartesianIndex[a], CartesianIndex[b]];
kdd[a_,b_] :=
	CartesianPair[CartesianIndex[a, D-1], CartesianIndex[b, D-1]];
kde[a_,b_] :=
	CartesianPair[CartesianIndex[a, D-4], CartesianIndex[b, D-4]];

gs[a_] :=
	DiracGamma[Momentum[a]];
gsd[a_] :=
	DiracGamma[Momentum[a,D],D];
gse[a_] :=
	DiracGamma[Momentum[a,D-4],D-4];

ga[5] =
	DiracGamma[5];
ga[6] =
	DiracGamma[6];
ga[7] =
	DiracGamma[7];
ga[a_] :=
	DiracGamma[LorentzIndex[a]]/; !IntegerQ[a];
gad[a_] :=
	DiracGamma[LorentzIndex[a,D],D]/; !IntegerQ[a];
gae[a_] :=
	DiracGamma[LorentzIndex[a,D-4],D-4]/; !IntegerQ[a];
ga[a_Integer] :=
	DiracGamma[ExplicitLorentzIndex[a]]/; (a=!=5 && a=!=6 && a=!=7);
gad[a_Integer] :=
	DiracGamma[ExplicitLorentzIndex[a,D],D]/; (a=!=5 && a=!=6 && a=!=7);
gae[a_Integer] :=
	DiracGamma[ExplicitLorentzIndex[a,D-4],D-4]/; (a=!=5 && a=!=6 && a=!=7);


tga[] :=
	DiracGamma[ExplicitLorentzIndex[0]];

cga[a_] :=
	DiracGamma[CartesianIndex[a]]/; !IntegerQ[a];
cgad[a_] :=
	DiracGamma[CartesianIndex[a,D-1],D]/; !IntegerQ[a];
cgae[a_] :=
	DiracGamma[CartesianIndex[a,D-4],D-4]/; !IntegerQ[a];

cgs[a_] :=
	DiracGamma[CartesianMomentum[a]]/; !IntegerQ[a];
cgsd[a_] :=
	DiracGamma[CartesianMomentum[a,D-1],D]/; !IntegerQ[a];
cgse[a_] :=
	DiracGamma[CartesianMomentum[a,D-4],D-4]/; !IntegerQ[a];

si[a_] :=
	PauliSigma[LorentzIndex[a]]/; !IntegerQ[a];
sid[a_] :=
	PauliSigma[LorentzIndex[a, D],D-1]/; !IntegerQ[a];
sie[a_] :=
	PauliSigma[LorentzIndex[a, D-4],D-4]/; !IntegerQ[a];

sis[a_] :=
	PauliSigma[Momentum[a]]/; !IntegerQ[a];
sisd[a_] :=
	PauliSigma[Momentum[a, D],D-1]/; !IntegerQ[a];
sise[a_] :=
	PauliSigma[Momentum[a, D-4],D-4]/; !IntegerQ[a];


csi[a_] :=
	PauliSigma[CartesianIndex[a]]/; !IntegerQ[a];
csid[a_] :=
	PauliSigma[CartesianIndex[a, D-1],D-1]/; !IntegerQ[a];
csie[a_] :=
	PauliSigma[CartesianIndex[a, D-4],D-4]/; !IntegerQ[a];

csis[a_] :=
	PauliSigma[CartesianMomentum[a]]/; !IntegerQ[a];
csisd[a_] :=
	PauliSigma[CartesianMomentum[a, D-1],D-1]/; !IntegerQ[a];
csise[a_] :=
	PauliSigma[CartesianMomentum[a, D-4],D-4]/; !IntegerQ[a];

lc[a__]:=
	Eps@@(LorentzIndex/@{a})/; FreeQ[{a},Rule] && (Length[{a}] === 4);

lcd[a__]:=
	Eps@@(LorentzIndex[#,D]&/@{a})/;FreeQ[{a},Rule] && (Length[{a}] === 4);

clc[a__]:=
	Eps@@(CartesianIndex/@{a})/; FreeQ[{a},Rule] && (Length[{a}] === 3);

clcd[a__]:=
	Eps@@(CartesianIndex[#,D-1]&/@{a})/;FreeQ[{a},Rule] && (Length[{a}] === 3);

lcl[{x___},{y___}]:=
	(Eps@@Join[LorentzIndex/@{x}, Momentum/@{y}]/; Length[Join[{x},{y}]]===4);

lcdl[{x___},{y___}]:=
	(Eps@@Join[Map[LorentzIndex[#, D]& ,{x}], Map[Momentum[#, D]& ,{y}]]/;	Length[Join[{x},{y}]]===4);

clcl[{x___},{y___}]:=
	(Eps@@Join[CartesianIndex/@{x}, CartesianMomentum/@{y}]/;	Length[Join[{x},{y}]]===3);

clcdl[{x___},{y___}]:=
	(Eps@@Join[Map[CartesianIndex[#, D-1]& ,{x}], Map[CartesianMomentum[#, D-1]& ,{y}]]/; Length[Join[{x},{y}]]===3);


clcl[{x___},{y___}]:=
	(Eps@@Join[CartesianIndex/@{x}, CartesianMomentum/@{y}]/;	Length[Join[{x},{y}]]===3);

clcdl[{x___},{y___}]:=
	(Eps@@Join[Map[CartesianIndex[#, D-1]& ,{x}], Map[CartesianMomentum[#, D-1]& ,{y}]]/; Length[Join[{x},{y}]]===3);


levicivita[x:Except[_?OptionQ].., opts:OptionsPattern[LeviCivita]] :=
	Eps@@Join[(LorentzIndex[#,OptionValue[LeviCivita,{opts},Dimension]]&/@{x})]/; Length[{x}]===4;

levicivital[{x:Except[_?OptionQ]..., opts1:OptionsPattern[LeviCivita]},{y:Except[_?OptionQ]..., opts2:OptionsPattern[LeviCivita]}] :=
	Eps@@Join[Map[LorentzIndex[#, OptionValue[LeviCivita,{opts1},Dimension]]& ,{x}],
	Map[Momentum[#, OptionValue[LeviCivita,{opts1},Dimension]]& ,{y}]]/; Length[{x,y}]===4 &&
	OptionValue[LeviCivita,{opts1},Dimension]===OptionValue[LeviCivita,{opts2},Dimension];

tosunf[a_, b_, c_] :=
	SUNF@@Map[SUNIndex, ({a,b,c} /. SUNIndex->Identity)];

tospinor[p_,m_:0,c_:1]:=
	Spinor[Momentum[p],m,c];

tospinorv[p_,m_:0,c_:1]:=
	Spinor[-Momentum[p],m,c];

tospinorD[p_,m_:0,c_:1]:=
	Spinor[Momentum[p,D],m,c];

tospinorvD[p_,m_:0,c_:1]:=
	Spinor[-Momentum[p,D],m,c];


gslp[a_,n_,nb_]:=
		1/2 gs[n] sp[a,nb];

gsln[a_,n_,nb_]:=
		1/2 gs[nb] sp[a,n];

gslr[a_,n_,nb_]:=
	gs[LightConePerpendicularComponent[a, Momentum[n], Momentum[nb]]];

gslpd[a_,n_,nb_]:=
		1/2 gsd[n] spd[a,nb];

gslnd[a_,n_,nb_]:=
		1/2 gsd[nb] spd[a,n];

gslrd[a_,n_,nb_]:=
	gsd[LightConePerpendicularComponent[a, Momentum[n,D], Momentum[nb,D]]];



galp[a_,n_,nb_]:=
		1/2 gs[n] fv[nb,a];

galn[a_,n_,nb_]:=
		1/2 gs[nb] fv[n,a];

galr[a_,n_,nb_]:=
	ga[LightConePerpendicularComponent[a, Momentum[n], Momentum[nb]]];

galpd[a_,n_,nb_]:=
		1/2 gsd[n] fvd[nb,a];

galnd[a_,n_,nb_]:=
	1/2 gsd[nb] fvd[n, a];

galrd[a_,n_,nb_]:=
	gad[LightConePerpendicularComponent[a, Momentum[n,D], Momentum[nb,D]]];


fvlp[a_,b_,n_,nb_]:=
	1/2 sp[a,n] fv[nb,b];

fvln[a_,b_,n_,nb_]:=
	1/2 sp[a,nb] fv[n,b];

fvlr[a_,b_,n_,nb_]:=
	fv[LightConePerpendicularComponent[a, Momentum[n], Momentum[nb]], LightConePerpendicularComponent[b, Momentum[n], Momentum[nb]]];


fvlpd[a_,b_,n_,nb_]:=
	1/2 spd[a,n] fvd[nb,b];

fvlnd[a_,b_,n_,nb_]:=
	1/2 spd[a,nb] fvd[n,b];

fvlrd[a_,b_,n_,nb_]:=
	fvd[LightConePerpendicularComponent[a, Momentum[n,D], Momentum[nb,D]], LightConePerpendicularComponent[b, Momentum[n,D], Momentum[nb,D]]];

mtlp[a_,b_,n_,nb_]:=
	1/2 fv[nb,a] fv[n,b];

mtln[a_,b_,n_,nb_]:=
	1/2 fv[n,a] fv[nb,b];

mtlr[a_,b_,n_,nb_]:=
	mt[LightConePerpendicularComponent[a, Momentum[n], Momentum[nb]], LightConePerpendicularComponent[b, Momentum[n], Momentum[nb]]];


mtlpd[a_,b_,n_,nb_]:=
	1/2 fvd[nb,a] fvd[n,b];

mtlnd[a_,b_,n_,nb_]:=
	1/2 fvd[n,a] fvd[nb,b];

mtlrd[a_,b_,n_,nb_]:=
	mtd[LightConePerpendicularComponent[a, Momentum[n,D], Momentum[nb,D]], LightConePerpendicularComponent[b, Momentum[n,D], Momentum[nb,D]]];


splp[a_,b_,n_,nb_]:=
	1/2 sp[n,a] sp[nb,b];

spln[a_,b_,n_,nb_]:=
	1/2 sp[nb,a] sp[n,b];

splr[a_,b_,n_,nb_]:=
	sp[LightConePerpendicularComponent[a, Momentum[n], Momentum[nb]],LightConePerpendicularComponent[b, Momentum[n], Momentum[nb]]];


splpd[a_,b_,n_,nb_]:=
	1/2 spd[n,a] spd[nb,b];

splnd[a_,b_,n_,nb_]:=
	1/2 spd[nb,a] spd[n,b];

splrd[a_,b_,n_,nb_]:=
	spd[LightConePerpendicularComponent[a, Momentum[n,D], Momentum[nb,D]],LightConePerpendicularComponent[b, Momentum[n,D], Momentum[nb,D]]];

FCPrint[1,"FeynCalcInternal.m loaded."];
End[]

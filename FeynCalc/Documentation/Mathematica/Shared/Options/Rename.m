(* ::Package:: *)

 


(* ::Section:: *)
(*Rename*)


(* ::Text:: *)
(*`Rename` is an option for `FeynAmpDenominatorSimplify` and `FCLoopPakOrder`.*)
(**)
(*In `FeynAmpDenominatorSimplify` it determines whether multi-loop integrals should be checked for symmetries under renamings of the loop momenta. The default value is `True`.*)
(**)
(*In `FCLoopPakOrder`, setting it to `True` makes the function return the original polynomial with the Feynman parameter variables renamed according to the canonical ordering. The default value is `False`.*)


(* ::Subsection:: *)
(*See also*)


(* ::Text:: *)
(*[Overview](Extra/FeynCalc.md), [FeynAmpDenominatorSimplify](FeynAmpDenominatorSimplify.md), [FCLoopPakOrder](FCLoopPakOrder.md).*)


(* ::Subsection:: *)
(*Examples*)


(* ::Text:: *)
(*These two integrals are identical up to the renaming $q_1 \leftrightarrow q_2$*)


FAD[{q1,m1},{q2,m2}]-FAD[{q2,m1},{q1,m2}]

FDS[%,q1,q2]


FDS[%%,q1,q2,Rename->False]

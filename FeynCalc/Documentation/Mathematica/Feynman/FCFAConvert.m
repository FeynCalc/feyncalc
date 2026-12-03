(* ::Package:: *)

 


(* ::Section:: *)
(*FCFAConvert*)


(* ::Text:: *)
(*`FCFAConvert[exp]` converts a FeynArts amplitude to FeynCalc.*)


(* ::Text:: *)
(*For examples on using `FCFAConvert` please examine the example calculations shipped with FeynCalc.*)


(* ::Text:: *)
(*FeynArts denotes explicit summations over indices with `SumOver[i, range]`. With the default setting `DropSumOver -> False` these objects are kept in the output. Setting `DropSumOver -> True` removes all of them, while `DropSumOver -> {SUNFIndex}` (or another list of index heads) removes only those over the given types of indices. This is safe whenever the summation index appears in every term of the diagram, because FeynCalc sums over repeated indices implicitly.*)


(* ::Text:: *)
(*If the summation index is completely absent from a diagram, the summation produces a nontrivial factor (e.g. the number of colors $N$) that is lost when the `SumOver` is dropped. In this case `FCFAConvert` emits the warning `FCFAConvert::sumOverWarn`.*)


(* ::Text:: *)
(*A diagram may also contain the summation index only in some of its terms. This can happen in models with four-fermion vertices that have several color structures (e.g. SMEFT with `$FermionLines = False`). In the terms without the index the summation yields a factor such as $N$, while in the other terms the index is an ordinary dummy index. Neither `DropSumOver -> True` (the factor is lost) nor replacing `SumOver[i, range]` by `range` (the other terms are overcounted) gives the correct result. For such diagrams `FCFAConvert` emits the warning `FCFAConvert::sumOverMixedWarn`. The safe way is to use `DropSumOver -> False`, expand the affected diagrams and replace each `SumOver` term by term: by its range in the terms that do not contain the index and by 1 in the terms that do.*)


(* ::Subsection:: *)
(*See also*)


(* ::Text:: *)
(*[Overview](Extra/FeynCalc.md).*)


(* ::Subsection:: *)
(*Examples*)

(* ::Package:: *)

{
FCTopology[tad1L, {FeynAmpDenominator[StandardPropagatorDenominator[
      Momentum[k1, D], 0, -m1^2, {1, 1}]]}, {k1}, {}, {}, {}],
FCTopology[tad2L, 
  {FAD[{k1, m1}], FAD[{k2,m2}], FAD[{k1 - k2,m3}]}, {k1, k2}, {}, {}, {}],
FCTopology[prop2Lv1, 
  {FAD[{k1}], FAD[{k2}], FAD[{k1-k2}] ,FAD[{k1-q}],FAD[{k2-q}]}, {k1, k2}, {q}, {Hold[SPD][q,q]->qq}, {}],
(*2L triangle non-planar template topology *)
FCTopology[tri2Lv1, {SFAD[{{k2, 0}, {0, 1}, 1}], SFAD[{{k1, 0}, {0, 1}, 1}], SFAD[{{k1 + k2, 0}, {0, 1}, 1}], SFAD[{{k1 + p1 + p2, 0}, {0, 1}, 1}], 
  SFAD[{{k1 + k2 + p2, 0}, {0, 1}, 1}], SFAD[{{k2 - p1, 0}, {0, 1}, 1}], SFAD[{{k1 - p1, 0}, {0, 1}, 1}]}, {k1, k2}, {p1, p2}, {}, {}],
(*2L triangle planar (double triangle) template topology *)
FCTopology[tri2Lv2, {SFAD[{{k2, 0}, {0, 1}, 1}], SFAD[{{k1, 0}, {0, 1}, 1}], SFAD[{{k2 - p2, 0}, {0, 1}, 1}], SFAD[{{k1 - p1, 0}, {0, 1}, 1}], 
  SFAD[{{k1 - p1 - p2, 0}, {0, 1}, 1}], SFAD[{{k1 + k2 - p1 - p2, 0}, {0, 1}, 1}], SFAD[{{k1 - k2, 0}, {0, 1}, 1}]}, {k1, k2}, {p1, p2}, {}, {}]                                                                     
}


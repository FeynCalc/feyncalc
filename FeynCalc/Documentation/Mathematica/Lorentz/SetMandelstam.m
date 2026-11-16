(* ::Package:: *)

 


(* ::Section:: *)
(*SetMandelstam*)


(* ::Text:: *)
(*`SetMandelstam[s, t, u, p1 , p2 , p3 , p4 , m1 , m2 , m3 , m4 ]` defines the Mandelstam variables  $s=(p_1+p_2)^2$, $t=(p_1+p_3)^2$, $u=(p_1+p_4)^2$ and sets the momenta on-shell: $p_1^2=m_1^2$, $p_2^2=m_2^2$, $p_3^2=m_3^2$, $p_4^2=m_4^2$. Notice that $p_1+p_2+p_3+p_4=0$ is assumed.*)


(* ::Text:: *)
(*`SetMandelstam[x, {p1, p2, p3, p4, p5}, {m1, m2, m3, m4, m5}]` defines $x[i, i+1] = (p_i+p_{i+1})^2$ for $i=1, \ldots, 4$ as well as $x[1, 5] = (p_1+p_5)^2$ and sets the $p_i$ on-shell. All other scalar products are expressed in terms of these variables. The same applies to any number $n$ of momenta, with $x[1, n] = (p_1+p_n)^2$ closing the chain. The $p_i$ satisfy: $p_1 + p_2 + p_3 + p_4 + p_5 = 0$.*)


(* ::Subsection:: *)
(*See also*)


(* ::Text:: *)
(*[Overview](Extra/FeynCalc.md), [Mandelstam](Mandelstam.md).*)


(* ::Subsection:: *)
(*Examples*)


(* ::Text:: *)
(*`SetMandelstam` assumes all momenta to be ingoing. For scattering processes with $p_1+p_2=p_3+p_4$, the outgoing momenta should be written with a minus sign.*)


FCClearScalarProducts[]

SetMandelstam[s,t,u,p1,p2,-p3,-p4,m1,m2,m3,m4];

SP[p1,p2]

SP[p1,p3]

SP[p1,p4]


(* ::Text:: *)
(*`SetMandelstam` simultaneously sets scalar products in $4$ and $D$ dimensions. This is controlled by the option `Dimension`.*)


SPD[p1,p2]

SPD[p1,p3]


(* ::Text:: *)
(*It is also possible to have more than just 4 momenta. For example, for $p1+p2=p3+p4+p5$ we can express all scalar products in terms of `x[i, i+1]` given by $(p_i+p_{i+1})^2$ and `x[1, 5]` given by $(p_1+p_5)^2$*)


FCClearScalarProducts[];

SetMandelstam[x, {p1, p2, -p3, -p4, -p5}, {m1, m2, m3, m4, m5}];

SPD[p4,p5]

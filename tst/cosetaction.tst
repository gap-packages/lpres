############################################################################
##
#W  cosetaction.tst 			The LPRES-package
##
##  FactorCosetAction
##

gap> START_TEST("cosetaction.tst");

# FactorCosetAction must act by the group, not by the free group
gap> G := ExamplesOfLPresentations( 1 );;
gap> K := Subgroup( G, [ Comm( G.1, G.2 ), Comm( G.2^G.1, G.4 ), Comm( G.2, G.4^G.1 ) ] );;
gap> act := FactorCosetAction( G, K );;
gap> IsIdenticalObj( Source( act ), G );
true
gap> G.1^act * G.2^act = (G.1*G.2)^act;
true
gap> Size( Image( act ) );
16
gap> Kernel( act ) = K;
true

#
gap> STOP_TEST("cosetaction.tst");

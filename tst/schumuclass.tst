############################################################################
##
#W  schumuclass.tst 			The LPRES-package
##
##  Schur multipliers if the class is too large
##

gap> START_TEST("schumuclass.tst");

# Schur multiplier functions for a class exceeding the nilpotency class
gap> IL := InfoLevel( InfoLPRES );;
gap> SetInfoLevel( InfoLPRES, 0 );
gap> F := FreeGroup( "a" );;
gap> G := AsLpGroup( F / [ F.1^2 ] );;
gap> FiniteRankSchurMultiplier( G, 3 );
fail
gap> FiniteRankSchurMultiplier( G, 1 );
Pcp-group with orders [  ]
gap> SetInfoLevel( InfoLPRES, 1 );
gap> FiniteRankSchurMultiplier( G, 3 );
#I  The group has a maximal nilpotent quotient of class 1
fail
gap> EpimorphismCoveringGroups( G, 3, 2 );
#I  The group has a maximal nilpotent quotient of class 1
fail
gap> EpimorphismCoveringGroups( AsLpGroup( F / [ F.1^2 ] ), 3, 2 );
#I  Class 1: 1 generators with relative orders: [ 2 ]
#I  The group has a maximal nilpotent quotient of class 1
fail
gap> SetInfoLevel( InfoLPRES, IL );

#
gap> STOP_TEST("schumuclass.tst");

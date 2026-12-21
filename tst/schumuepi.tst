############################################################################
##
#W  schumuepi.tst 			The LPRES-package
##
##  Epimorphisms between Schur multipliers
##

gap> START_TEST("schumuepi.tst");

# epimorphisms between Schur multipliers of the same quotient
gap> G := ExamplesOfLPresentations( 1 );;
gap> epi := EpimorphismFiniteRankSchurMultipliers( G, 3, 3 );;
gap> Range( epi ) = FiniteRankSchurMultiplier( G, 3 );
true
gap> ForAll( GeneratorsOfGroup( Source( epi ) ), x -> x^epi = x );
true
gap> EpimorphismCoveringGroups( G, 2, 3 );
fail
gap> F := FreeGroup( "a" );; IL := InfoLevel( InfoLPRES );;
gap> SetInfoLevel( InfoLPRES, 0 );
gap> EpimorphismFiniteRankSchurMultipliers( AsLpGroup( F / [ F.1^2 ] ), 3, 1 );
fail
gap> SetInfoLevel( InfoLPRES, IL );

#
gap> STOP_TEST("schumuepi.tst");

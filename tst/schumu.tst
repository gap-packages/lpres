############################################################################
##
#W  schumu.tst 			The LPRES-package
##
##  Schur multipliers and covering groups
##

gap> START_TEST("schumu.tst");

# covering groups if a generator of infinite order follows one of finite order
gap> F := FreeGroup( "a", "b" );;
gap> G := AsLpGroup( F / [ F.1^2 ] );;
gap> FiniteRankSchurMultiplier( G, 2 );;
gap> IsConfluent( CoveringGroups( G )[2].Pccol );
true
gap> F := FreeGroup( "a", "b", "c" );;
gap> G := AsLpGroup( F / [ F.2^2 ] );;
gap> FiniteRankSchurMultiplier( G, 1 );
Pcp-group with orders [  ]
gap> IsConfluent( CoveringGroups( G )[1].Pccol );
true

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
gap> STOP_TEST("schumu.tst");

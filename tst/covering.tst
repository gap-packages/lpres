############################################################################
##
#W  covering.tst 			The LPRES-package
##
##  Covering groups
##

gap> START_TEST("covering.tst");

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

#
gap> STOP_TEST("covering.tst");

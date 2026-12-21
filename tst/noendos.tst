############################################################################
##
#W  noendos.tst 			The LPRES-package
##
##  L-presentations without endomorphisms
##

gap> START_TEST("noendos.tst");

# L-presentations without endomorphisms
gap> F := FreeGroup( "a", "b" );;
gap> G := LPresentedGroup( F, [ F.1^2, Comm( F.1, F.2 ) ], [], [ F.2^4 ] );;
gap> Size( Source( EpimorphismFromFpGroup( G, 2 ) ) );
8
gap> NilpotentQuotient( G );
Pcp-group with orders [ 2, 4 ]
gap> AbelianInvariants( G );
[ 2, 4 ]
gap> IndexInWholeGroup( Subgroup( G, [ G.2 ] ) );
2

#
gap> STOP_TEST("noendos.tst");

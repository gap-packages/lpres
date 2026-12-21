############################################################################
##
#W  nq.tst 			The LPRES-package
##
##  Nilpotent quotients
##

gap> START_TEST("nq.tst");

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

# NqEpimorphismNilpotentQuotient beyond the largest nilpotent quotient of a
# group which is not known to be invariantly L-presented
gap> F := FreeGroup( "a" );;
gap> G := LPresentedGroup( F, [ F.1^2 ], [ GroupHomomorphismByImages( F, F, [ F.1 ], [ F.1^3 ] ) ], [ F.1^8 ] );;
gap> SetUnderlyingInvariantLPresentation( G, UnderlyingAscendingLPresentation( G ) );
gap> NilpotentQuotient( G );
Pcp-group with orders [ 2 ]
gap> NqEpimorphismNilpotentQuotient( G, 4 );
[ a ] -> [ g1 ]

#
gap> STOP_TEST("nq.tst");

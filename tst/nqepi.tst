############################################################################
##
#W  nqepi.tst 			The LPRES-package
##
##  Epimorphisms onto nilpotent quotients
##

gap> START_TEST("nqepi.tst");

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
gap> STOP_TEST("nqepi.tst");

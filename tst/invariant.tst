############################################################################
##
#W  invariant.tst 			The LPRES-package
##
##  IsInvariantLPresentation
##

gap> START_TEST("invariant.tst");

# IsInvariantLPresentation if the nilpotent quotients give no obstruction
gap> F := FreeGroup( "a", "b" );;
gap> G := LPresentedGroup( F, [ F.1^2 ], [ GroupHomomorphismByImages( F, F,
> [ F.1, F.2 ], [ F.1*F.2, F.2 ] ) ], [ F.2 ] );;
gap> IL := InfoLevel( InfoWarning );; SetInfoLevel( InfoWarning, 0 );
gap> IsInvariantLPresentation( G );
Error, cannot decide whether <G> is invariantly L-presented
gap> SetInfoLevel( InfoWarning, IL );

#
gap> STOP_TEST("invariant.tst");

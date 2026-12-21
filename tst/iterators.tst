############################################################################
##
#W  iterators.tst 			The LPRES-package
##
##  Iterators over nilpotent quotients
##

gap> START_TEST("iterators.tst");

# iterators over nilpotent quotients must recognize the largest one
gap> F := FreeGroup( "a", "b" );;
gap> D8 := F / [ F.1^2, F.2^2, (F.1*F.2)^4 ];;
gap> List( NilpotentQuotientIterator( AsLpGroup( D8 ) ), Size );
[ 4, 8 ]
gap> List( NqEpimorphismNilpotentQuotientIterator( AsLpGroup( D8 ) ),
> epi -> Size( Range( epi ) ) );
[ 4, 8 ]
gap> IL := InfoLevel( InfoWarning );; SetInfoLevel( InfoWarning, 0 );
gap> it := LowerCentralSeriesIterator( AsLpGroup( D8 ) );;
gap> IsDoneIterator( it );
false
gap> IsGroup( NextIterator( it ) );
true
gap> it2 := ShallowCopy( it );;
gap> IsGroup( NextIterator( it ) );
true
gap> IsDoneIterator( it );
true
gap> IsDoneIterator( it2 );
false
gap> SetInfoLevel( InfoWarning, IL );
gap> G := ExamplesOfLPresentations( 1 );;
gap> it := NilpotentQuotientIterator( G );;
gap> List( [ 1 .. 4 ], i -> Size( NextIterator( it ) ) );
[ 8, 32, 128, 256 ]
gap> IsDoneIterator( it );
false

# ... also if the L-presentation is not known to be invariant
gap> F := FreeGroup( "a" );;
gap> G := LPresentedGroup( F, [ F.1^2 ], [ GroupHomomorphismByImages( F, F, [ F.1 ], [ F.1^3 ] ) ], [ F.1^8 ] );;
gap> SetUnderlyingInvariantLPresentation( G, UnderlyingAscendingLPresentation( G ) );
gap> NilpotentQuotient( G );;
gap> List( NilpotentQuotientIterator( G ), Size );
[ 2 ]

#
gap> STOP_TEST("iterators.tst");

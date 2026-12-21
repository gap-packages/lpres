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

# IsInvariantLPresentation if the nilpotent quotients give no obstruction
gap> F := FreeGroup( "a", "b" );;
gap> G := LPresentedGroup( F, [ F.1^2 ], [ GroupHomomorphismByImages( F, F,
> [ F.1, F.2 ], [ F.1*F.2, F.2 ] ) ], [ F.2 ] );;
gap> IL := InfoLevel( InfoWarning );; SetInfoLevel( InfoWarning, 0 );
gap> IsInvariantLPresentation( G );
Error, cannot decide whether <G> is invariantly L-presented
gap> SetInfoLevel( InfoWarning, IL );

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

#
gap> STOP_TEST("nq.tst");

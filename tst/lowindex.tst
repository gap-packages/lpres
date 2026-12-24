############################################################################
##
#W  lowindex.tst 			The LPRES-package
##
##  Low index subgroups
##

gap> START_TEST("lowindex.tst");

# LowIndexSubgroupsLpGroupIterator must not return a subgroup twice
gap> G := ExamplesOfLPresentations( 2 );;
gap> it := LowIndexSubgroupsLpGroupIterator( G, 1, 3 );;
gap> it2 := ShallowCopy( it );;
gap> L := [];; while not IsDoneIterator( it ) do Add( L, NextIterator( it ) ); od;
gap> Length( L );
8
gap> Set( L, CosetTableInWholeGroup ) =
> Set( LowIndexSubgroupsLpGroupByFpGroup( G, 1, 3 ), CosetTableInWholeGroup );
true
gap> Length( Set( L, CosetTableInWholeGroup ) );
8
gap> n := 0;; for U in it2 do n := n + 1; od; n;
8

#
gap> STOP_TEST("lowindex.tst");

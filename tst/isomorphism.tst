############################################################################
##
#W  isomorphism.tst 			The LPRES-package
##
##  IsomorphismLpGroup for subgroups
##

gap> START_TEST("isomorphism.tst");

# IsomorphismLpGroup for a subgroup must map into its range
gap> G := ExamplesOfLPresentations( 1 );;
gap> K := Subgroup( G, [ Comm( G.1, G.2 ), Comm( G.2^G.1, G.4 ), Comm( G.2, G.4^G.1 ) ] );;
gap> iso := IsomorphismLpGroup( K );;
gap> ForAll( MappingGeneratorsImages( iso )[2], x -> x in Range( iso ) );
true

#
gap> STOP_TEST("isomorphism.tst");

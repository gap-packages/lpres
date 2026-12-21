############################################################################
##
#W  homs.tst 			The LPRES-package
##
##  Images under homomorphisms
##

gap> START_TEST("homs.tst");

# images under homomorphisms given on generators other than the free ones
gap> G := ExamplesOfLPresentations( 1 );; a := G.1;; b := G.2;; c := G.3;; d := G.4;;
gap> gens := [ a*b, c, d, b^a, a ];;
gap> f := GroupHomomorphismByImagesNC( G, G, gens, gens );;
gap> List( gens, x -> UnderlyingElement( x^f ) ) = List( gens, UnderlyingElement );
true

# ... in particular from a proper subgroup
gap> K := Subgroup( G, [ Comm( a, b ), Comm( b^a, d ), Comm( b, d^a ) ] );;
gap> IndexInWholeGroup( K );
16
gap> f := GroupHomomorphismByImagesNC( K, G, GeneratorsOfGroup( K ), GeneratorsOfGroup( K ) );;
gap> UnderlyingElement( (K.1 * K.2^-1)^f ) = UnderlyingElement( K.1 * K.2^-1 );
true

# ... if the element is a word in these generators only modulo relators
gap> perms := MappingGeneratorsImages( FactorCosetAction( G, K ) )[2];;
gap> U := Subgroup( G, [ b, c, a*b*a, a*c*a ] );; IndexInWholeGroup( U );
2
gap> f := GroupHomomorphismByImagesNC( U, Group( perms ), GeneratorsOfGroup( U ),
> [ perms[2], perms[3], perms[2]^perms[1], perms[3]^perms[1] ] );;
gap> d^f = perms[4];
true
gap> (a*d*a^-1)^f = perms[4]^perms[1];
true
gap> a^f;
fail

#
gap> STOP_TEST("homs.tst");

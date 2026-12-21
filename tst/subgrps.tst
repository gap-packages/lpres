############################################################################
##
#W  subgrps.tst 			The LPRES-package
##
##  Subgroups and homomorphisms
##

gap> START_TEST("subgrps.tst");

# IsomorphismLpGroup for a subgroup must map into its range
gap> G := ExamplesOfLPresentations( 1 );;
gap> K := Subgroup( G, [ Comm( G.1, G.2 ), Comm( G.2^G.1, G.4 ), Comm( G.2, G.4^G.1 ) ] );;
gap> iso := IsomorphismLpGroup( K );;
gap> ForAll( MappingGeneratorsImages( iso )[2], x -> x in Range( iso ) );
true

# images under homomorphisms given on generators other than the free ones
gap> G := ExamplesOfLPresentations( 1 );; a := G.1;; b := G.2;; c := G.3;; d := G.4;;
gap> gens := [ a*b, c, d, b^a, a ];;
gap> f := GroupHomomorphismByImagesNC( G, G, gens, gens );;
gap> List( gens, x -> UnderlyingElement( x^f ) ) = List( gens, UnderlyingElement );
true
gap> K := Subgroup( G, [ Comm( a, b ), Comm( b^a, d ), Comm( b, d^a ) ] );;
gap> iso := IsomorphismLpGroup( K );;
gap> List( GeneratorsOfGroup( K ), x -> UnderlyingElement( x^iso ) ) =
> List( MappingGeneratorsImages( iso )[2], UnderlyingElement );
true
gap> UnderlyingElement( (K.1 * K.2^-1)^iso ) =
> UnderlyingElement( K.1^iso * (K.2^iso)^-1 );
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

# FactorCosetAction must act by the group, not by the free group
gap> G := ExamplesOfLPresentations( 1 );;
gap> K := Subgroup( G, [ Comm( G.1, G.2 ), Comm( G.2^G.1, G.4 ), Comm( G.2, G.4^G.1 ) ] );;
gap> act := FactorCosetAction( G, K );;
gap> IsIdenticalObj( Source( act ), G );
true
gap> G.1^act * G.2^act = (G.1*G.2)^act;
true
gap> Size( Image( act ) );
16
gap> Kernel( act ) = K;
true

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
gap> STOP_TEST("subgrps.tst");

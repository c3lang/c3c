module enum_vector_ordinal @test;

enum Foo { ABC, DEF, GHI, JKL }
enum Bar : char { X, Y, Z }

int[<3>] ordinals = { 1, 3, 2 };
char[<2>] char_ordinals = { 2, 0 };

fn void enum_vector_ordinal()
{
	Foo[<3>] f = { DEF, JKL, ABC };
	assert(f.ordinal == { 1, 3, 0 });
	Bar[<2>] b = { Z, Y };
	char[<2>] c = b.ordinal;
	assert(c == { 2, 1 });
	assert((int[<3>])f == { 1, 3, 0 });
	assert((long[<2>])b == { 2, 1 });
}

fn void enum_vector_from_ordinal()
{
	Foo[<3>] f = Foo::from_ordinal(ordinals);
	assert(f == { DEF, JKL, GHI });
	assert(Foo::from_ordinal(f.ordinal) == f);
	Bar[<2>] b = Bar::from_ordinal(char_ordinals);
	assert(b == { Z, X });
	assert(Bar::from_ordinal(ordinals.xz) == { Y, Z });
	assert(Foo::from_ordinal((long[<2>])char_ordinals) == { GHI, ABC });
	assert((Foo[<3>])ordinals == { DEF, JKL, GHI });
	assert((Bar[<2>])char_ordinals == { Z, X });
}

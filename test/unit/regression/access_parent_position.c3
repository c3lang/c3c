module access_parent_position @test;

enum Col { RED, GREEN, BLUE }
struct Foo { int[<2>] v; Col c; }

macro @pc(#x) => #x.popcount();

fn void method_on_ordinal()
{
	Col c = BLUE;
	Foo f = { .c = GREEN };
	assert(c.ordinal.popcount() == 1);
	assert(f.c.ordinal.popcount() == 1);
	assert(@pc(c.ordinal) == 1);
	assert($defined(c.ordinal.popcount));
}

fn void swizzle_on_subscript_as_parent()
{
	int[<2>][2] av = { { 1, 3 }, { 7, 15 } };
	assert(av[1].y.popcount() == 4);
	assert(@pc(av[0].y) == 2);
	assert($defined(av[1].y.popcount()));
}

fn void address_of_swizzle_on_subscript()
{
	int[<2>][2] av;
	int* p = &av[1].y;
	*p = 5;
	assert(p == &av[1][1]);
	assert(av[1].y == 5);
	Foo[2] fs;
	int* q = &fs[1].v.x;
	*q = 7;
	assert(fs[1].v.x == 7);
}

// An enum value splats into a vector of that enum; enum vectors convert to and from int vectors explicitly.
module enum_vector_splat;

enum Colour { RED, GREEN, BLUE }
enum Size : char (int val) { SMALL { 100 }, LARGE { 200 } }

const Colour[<2>] CONST_SPLAT = Colour.BLUE;

fn Colour[<2>] ret_splat(Colour c) => c;
fn Colour[<3>] pass_through(Colour[<3>] v) => v;
macro @mac_splat(Colour[<2>] v) => v;

alias SimdColour = Colour[<4:simd>];

fn void splat_assign() @test
{
	Colour[<2>] a = Colour.GREEN;
	assert(a == { Colour.GREEN, Colour.GREEN });
	Colour c = Colour.BLUE;
	a = c;
	assert(a == { Colour.BLUE, Colour.BLUE });
	Size[<2>] s = Size.LARGE;
	assert(s == { Size.LARGE, Size.LARGE });
	SimdColour sv = c;
	assert(sv == { Colour.BLUE, Colour.BLUE, Colour.BLUE, Colour.BLUE });
}

fn void splat_call_return() @test
{
	assert(ret_splat(Colour.RED) == { Colour.RED, Colour.RED });
	Colour c = Colour.GREEN;
	assert(pass_through(c) == { Colour.GREEN, Colour.GREEN, Colour.GREEN });
	assert(@mac_splat(Colour.BLUE) == { Colour.BLUE, Colour.BLUE });
}

fn void splat_const() @test
{
	assert(CONST_SPLAT == { Colour.BLUE, Colour.BLUE });
	var $v = (Colour[<2>])Colour.GREEN;
	assert($v == { Colour.GREEN, Colour.GREEN });
}

fn void splat_optional() @test
{
	Colour? oc = Colour.GREEN;
	Colour[<2>]? ov = oc;
	assert(ov!! == { Colour.GREEN, Colour.GREEN });
}

fn void explicit_int_vector_casts() @test
{
	assert((int[<2>])Colour.BLUE == { 2, 2 });
	assert((char[<2>])Colour.GREEN == { 1, 1 });
	Colour[<2>] v = { Colour.RED, Colour.BLUE };
	assert((int[<2>])v == { 0, 2 });
	assert((Colour[<2>])(int[<2>]){ 2, 1 } == { Colour.BLUE, Colour.GREEN });
	assert((Colour[<2>])1 == { Colour.GREEN, Colour.GREEN });
}

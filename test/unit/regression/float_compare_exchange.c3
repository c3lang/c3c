module float_compare_exchange;

fn void floats() @test
{
	float x = 1.5f;
	assert(mem::compare_exchange(&x, 1.5f, 2.5f) == 1.5f);
	assert(x == 2.5f);
	assert(mem::compare_exchange(&x, 1.5f, 3.5f) == 2.5f);
	assert(x == 2.5f);
}

fn void doubles() @test @if($$POINTER_SIZE >= 64)
{
	double x = 1.5;
	assert(mem::compare_exchange(&x, 1.5, 2.5) == 1.5);
	assert(x == 2.5);
	assert(mem::compare_exchange(&x, 1.5, 3.5) == 2.5);
	assert(x == 2.5);
}

fn void compares_bits() @test
{
	float zero = 0;
	float minus_zero = -0.0f;
	assert(mem::compare_exchange(&zero, minus_zero, 1.0f) == 0);
	assert(zero == 0);
	float nan = bitcast(0x7fc00000u, float);
	float x = nan;
	mem::compare_exchange(&x, nan, 1.0f);
	assert(x == 1.0f);
}

module test::inline_asm::aarch64_table @feat(AARCH64);

fn void float_variables() @test
{
	double x = 2;
	double y = 3;
	double z = 4;
	double result;
	float small = 1.5f;
	asm
	{
		fmadd result, x, y, z;
		fadd small, small, small;
	}
	assert(result == 10 && small == 3);
}

fn void conversions() @test
{
	double x = -10.5;
	long truncated;
	long bits;
	double back;
	asm
	{
		fcvtzs truncated, x;
		fmov bits, x;
		scvtf back, truncated;
	}
	assert(truncated == -10 && bits == bitcast(x, long) && back == -10);
}

fn void vectors() @test
{
	int[4] values = { 1, 2, 3, 4 };
	int sum;
	int[4] doubled;
	asm
	{
		ldr $q0, [&values];
		add $v1_4s, $v0_4s, $v0_4s;
		str $q1, [&doubled];
		addv $s0, $v1_4s;
		fmov sum, $s0;
	}
	assert(sum == 20 && doubled == { 2, 4, 6, 8 });
}

fn void compare_with_zero() @test
{
	int[4] values = { 1, 0, 3, 0 };
	int[4] is_zero;
	asm
	{
		ldr $q0, [&values];
		cmeq $v0_4s, $v0_4s, 0;
		str $q0, [&is_zero];
		yield;
	}
	assert(is_zero == { 0, -1, 0, -1 });
}

fn void accumulate() @test
{
	int[4] values = { 1, 2, 3, 4 };
	int[4] sum = { 10, 10, 10, 10 };
	asm
	{
		ldr $q2, [&values];
		ldr $q3, [&sum];
		mla $v3_4s, $v2_4s, $v2_4s;
		str $q3, [&sum];
	}
	assert(sum == { 11, 14, 19, 26 });
}

fn void read_and_written_variables() @test
{
	long value = 5;
	long* p = &value;
	long old = 5;
	long new_value = 9;
	uint field = 0xFFFF_FFFF;
	uint source = 0xAB00;
	asm
	{
		casal old, new_value, [p];
		bfm field, source, 8, 15;
	}
	assert(old == 5 && value == 9);
	assert(field == 0xFFFF_FFAB);
}

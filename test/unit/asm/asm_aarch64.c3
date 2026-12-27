module test::inline_asm::aarch64 @feat(AARCH64);

int global = 10;

fn void read_modify_write() @test
{
	int x;
	int y;
	asm
	{
		mov x, 4;
		mov y, 5;
		mov y, 6;
	}
	assert(x == 4 && y == 6);
	int a = 1;
	int b = 2;
	asm
	{
		str x, [&a];
		ldr b, [&a];
		add b, b, 1;
		movk y, 0xFFFF;
	}
	assert(a == 4 && b == 5 && y == 0xFFFF);
}

fn void register_sizes() @test
{
	uint x = 0x80000001;
	uint y;
	asm
	{
		add $w9, x, x;
		mov y, $w9;
	}
	assert(y == 2);
}

fn void negative_immediate() @test
{
	long m;
	asm { mov m, -3; }
	assert(m == -3);
}

fn void checked_expression() @test
{
	long v = 42;
	long* ptr = &v;
	long res;
	asm
	{
		mov $x9, (*ptr);
		mov res, $x9;
	}
	assert(res == 42);
}

fn void addresses() @test
{
	int[8] buffer = { 1, 2, 3, 4, 5, 6, 7, 8 };
	int* p = &buffer[2];
	long index = 3;
	int a;
	int b;
	int c;
	int d;
	asm
	{
		ldr a, [&buffer + 0];
		ldr b, [&buffer + 12];
		ldr c, [p - 4];
		ldr d, [p + index << 2];
	}
	assert(a == 1 && b == 4 && c == 2 && d == 6);
	asm { ldr a, [&global]; add a, a, 1; str a, [&global]; }
	assert(global == 11);
}

fn int increase_parameter(int x) @noinline
{
	asm
	{
		ldr $w9, [&x + 0];
		add $w9, $w9, 1;
		str $w9, [&x + 0];
	}
	return x;
}

fn int write_parameter(int x) @noinline
{
	int* p;
	asm { mov p, &x; }
	*p = 9;
	return x;
}

fn void parameter_address() @test
{
	assert(increase_parameter(5) == 6);
	assert(write_parameter(5) == 9);
}

fn void clobbered_registers() @test
{
	long a = 1;
	long b = 2;
	long c;
	asm
	{
		mov $x0, 100;
		mov $x8, 100;
		mov $x9, 100;
		add c, a, b;
	}
	assert(a == 1 && b == 2 && c == 3);
}

fn int naked_compile_time() @naked @noinline
{
	asm { mov $w0, 1; }
	$for var $i = 2; $i < 4; $i++:
		asm { add $w0, $w0, ($i); }
	$endfor
	asm { ret; }
}

fn void naked_with_compile_time_loop() @test
{
	assert(naked_compile_time() == 6);
}

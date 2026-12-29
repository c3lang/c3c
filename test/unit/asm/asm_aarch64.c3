module test::inline_asm::aarch64 @feat(AARCH64);

int global = 10;

alias AddMul = fn long(long a, long b);

fn long add_mul(long a, long b) @noinline => a * 10 + b;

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

fn void exclusive() @test
{
	long value = 5;
	long* p = &value;
	long old;
	long new;
	int status;
	asm
	{
	RETRY:
		ldaxr old, [p];
		add new, old, 1;
		stlxr status, new, [p];
		cbnz status, RETRY;
	}
	assert(old == 5 && value == 6);
}

fn void call_function() @test
{
	long res;
	long keep = 5;
	asm
	{
		mov $x0, 4;
		mov $x1, 2;
		bl &add_mul;
		mov res, $x0;
	}
	assert(res == 42 && keep == 5);
	AddMul func = &add_mul;
	asm
	{
		mov $x0, 5;
		mov $x1, 2;
		blr func;
		mov res, $x0;
	}
	assert(res == 52);
}

fn void change_saved_registers() @naked @noinline @local
{
	asm { mov $x19, 77; mov $x20, 77; ret; }
}

fn long call_with_clobber(long a) @noinline @local
{
	long b = a * 3;
	long c = a * 5;
	asm @clobber($x19, $x20) { bl &change_saved_registers; }
	return b * 100 + c;
}

fn long string_with_clobber(long* p) @noinline @local
{
	long a = @volatile_load(*p);
	asm("mov x0, #77\nmov x8, #77\nmov x9, #77") @clobber($x0, $x8, $x9);
	return a * 3;
}

fn void clobber_registers() @test
{
	assert(call_with_clobber(2) == 610);
	long a = 5;
	assert(string_with_clobber(&a) == 15);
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

module test::inline_asm::aarch64_labels @feat(AARCH64);

macro int count_bits(uint value)
{
	int count = 0;
	uint v = value;
	uint t;
	asm
	{
	NEXT:
		cbz v, DONE;
		sub t, v, 1;
		and v, v, t;
		add count, count, 1;
		b NEXT;
	DONE:
	}
	return count;
}

// The same label several times in a function
fn void labels_in_macros() @test
{
	assert(count_bits(0) + count_bits(1) == 1);
	assert(count_bits(0xF0F0) == 8);
	for (uint i = 0; i < 4; i++) assert(count_bits(i) == (int)i.popcount());
}

fn int max_asm(int a, int b) @noinline
{
	int res = a;
	asm
	{
		cmp b, a;
		b.le DONE;
		mov res, b;
	DONE:
	}
	return res;
}

fn void skipped_write() @test
{
	assert(max_asm(1, 2) == 2);
	assert(max_asm(5, 2) == 5);
	assert(max_asm(-5, -7) == -5);
}

fn void address_of_label() @test
{
	int a = 1;
	asm
	{
		adr $x9, TARGET;
		br $x9;
		mov a, 5;
	TARGET:
		add a, a, 1;
	}
	assert(a == 2);
	asm
	{
		tbz a, 0, SKIP;
		mov a, 7;
	SKIP:
	}
	assert(a == 2);
}

fn int sum_steps(int count, int step, int* last_count) @noinline
{
	int sum = 0;
	int last = step;
	asm
	{
	LOOP:
		add sum, sum, step;
		subs count, count, 1;
		mov last, count;
		b.ne LOOP;
	}
	*last_count = last;
	return sum;
}

// 'last' and 'step' start with the same value, but can't share a register because of the loop
fn void loop_keeps_input() @test
{
	int last;
	assert(sum_steps(4, 7, &last) == 28);
	assert(last == 0);
}

struct Values @local
{
	long[4] a;
}

fn Values naked_struct() @naked @local
{
	asm { mov $x9, 9; str $x9, [$x8]; ret; }
}

fn void naked_keeps_return_pointer() @test
{
	assert(naked_struct().a[0] == 9);
}

module test::inline_asm::x64_memory @feat(X86_64);

fn long add_five(long a, long b) @noinline => a + b + 5;

fn long load_before_store(long* p, bool use_value) @noinline
{
	long value = *p;
	asm @pure { movq [p], 9; }
	if (use_value) return add_five(1, value) * 2;
	return 0;
}

fn void store_through_pointer() @test
{
	long x = 1;
	assert(load_before_store(&x, true) == 14 && x == 9);
}

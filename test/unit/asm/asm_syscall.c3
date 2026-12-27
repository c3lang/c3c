module test::inline_asm::syscall @feat(DARWIN);

// The kernel changes a second result register and the flags.
fn uptr keep_registers(uptr a, uptr b, uptr c, uptr d, uptr e) @noinline
{
	$if $feat(X86_64):
		asm { movq $rax, 0x2000014; syscall; }
	$else
		asm { mov $x16, 20; svc 0x80; }
	$endif
	return a + b * 10 + c * 100 + d * 1000 + e * 10000;
}

fn void registers() @test
{
	assert(keep_registers(1, 2, 3, 4, 5) == 54321);
}

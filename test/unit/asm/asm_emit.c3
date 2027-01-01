module asm_emit_test @test;

fn void instruction_aarch64() @feat(AARCH64)
{
	long x = 40;
	long y = 2;
	asm
	{
		mov $x9, x;
		mov $x10, y;
		emit 0x8b0a0129; // add x9, x9, x10
		mov x, $x9;
	}
	test::eq(x, 42);
}

fn void instruction_x64() @feat(X86_64)
{
	long x = 40;
	long y = 2;
	asm
	{
		movq $rcx, x;
		movq $rdx, y;
		emit x"4801d1"; // addq %rdx, %rcx
		movq x, $rcx;
	}
	test::eq(x, 42);
}

fn void data() @feat(AARCH64 & !OPENBSD) // OpenBSD code is execute-only
{
	char* text;
	asm
	{
		adr text, DATA;
		b END;
	DATA:
		emit "Hello, emit";
		emit 1.5f;
	END:
	}
	test::eq(((ZString)text).str_view(), "Hello, emit");
	test::eq(mem::load((float*)(text + 12), 1), 1.5f);
}

fn void data_x64() @feat(X86_64 & !OPENBSD) // OpenBSD code is execute-only
{
	char* text;
	asm
	{
		leaq text, [&DATA];
		jmp END;
	DATA:
		emit "Hello, emit";
		emit 1.5f;
	END:
	}
	test::eq(((ZString)text).str_view(), "Hello, emit");
	test::eq(mem::load((float*)(text + 12), 1), 1.5f);
}

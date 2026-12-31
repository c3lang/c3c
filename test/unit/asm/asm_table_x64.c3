module test::inline_asm::x64_table @feat(X86_64);

fn void operand_counts() @test
{
	long x = 7;
	long y = -3;
	long z;
	long low;
	long high;
	asm
	{
		imulq z, x, 1000;
		movq $rax, x;
		imulq y;
		movq low, $rax;
		movq high, $rdx;
		imulq x, y;
		imulq y, 5;
	}
	assert(z == 7000 && low == -21 && high == -1 && x == -21 && y == -15);
}

fn void bits() @test
{
	uint x = 0b101000;
	uint first;
	uint last;
	char carry;
	char is_zero;
	uint mask = 0b010111;
	asm
	{
		bsfl first, x;
		bsrl last, x;
		testl x, [&mask];
		setz is_zero;
		btrl x, 3;
		setc carry;
	}
	assert(is_zero == 1 && first == 3 && last == 5 && x == 0b100000 && carry == 1);
}

fn void vectors() @test
{
	int[4] from = { 1, 2, 3, 4 };
	int[4] to;
	asm
	{
		movdqu $xmm0, [&from];
		pshufd $xmm1, $xmm0, 27;
		paddd $xmm1, $xmm0;
		movdqu [&to], $xmm1;
	}
	assert(to == { 5, 5, 5, 5 });
}

fn void conversion() @test
{
	long x = -5;
	double y;
	long z;
	asm
	{
		cvtsi2sdq $xmm0, x;
		cvtsi2sdq $xmm1, [&x];
		addsd $xmm0, $xmm1;
		movsd [&y], $xmm0;
		cvttsd2siq z, $xmm0;
	}
	assert(y == -10 && z == -10);
}

fn void string_copy() @test
{
	char[8] from = "abcdefgh";
	char[8] to;
	void* source = &from;
	void* target = &to;
	asm
	{
		movq $rsi, source;
		movq $rdi, target;
		movsl;
		movsl;
	}
	assert(to == from);
}

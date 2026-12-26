module test::inline_asm::asm_string;

fn void test_asm_string() @test
{
	int x = 1;
	asm("nop");
	assert(x == 1);
}

fn void string_braces() @test
{
	$if $feat(X86_64):
		asm("jmp ${:private}skip${:uid}\n vaddps %zmm1, %zmm2, %zmm3 {%k1}{z}\n ${:private}skip${:uid}:");
	$endif
	$if $feat(AARCH64):
		asm("b ${:private}skip${:uid}\n tbl v0.16b, {v1.16b}, v2.16b\n ${:private}skip${:uid}:");
	$endif
}

module test::inline_asm::asm_string_x64 @feat(X86_64);

fn void string_labels() @test
{
	for (int i = 0; i < 2; i++)
	{
		asm("jmp ${:private}skip${:uid}\n ud2\n ${:private}skip${:uid}: # $$1 {braces} | %");
	}
}

fn void string_adjacent_escapes() @test
{
	asm("");
	asm("# $$${:uid}{}${:private}$$$$%%");
}

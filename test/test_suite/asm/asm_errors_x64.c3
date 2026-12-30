// #opt: --use-stdlib=no
// #target: linux-x64
module test;

fn void func() {}

fn void missing_label()
{
	asm { jmp FOO; } // #error: There is no label 'FOO' in this asm block.
}

fn void duplicate_label()
{
	asm
	{
	FOO:
		nop;
	FOO: // #error: Duplicate ASM label 'FOO'.
		nop;
	}
}

fn void label_from_other_block()
{
	asm { FOO: nop; }
	asm { jmp FOO; } // #error: There is no label 'FOO' in this asm block.
}

fn void label_as_value()
{
	asm
	{
	FOO:
		movq $rax, FOO; // #error: A label can't be used in this slot.
	}
}

fn void label_address_as_value()
{
	asm
	{
	FOO:
		movq $rax, &FOO; // #error: The address of a label can't be used here, use 'LABEL' to jump to it, or '[&LABEL]' for the memory at the label.
	}
}

fn void address_16()
{
	asm { movl $eax, [$bx]; } // #error: '$bx' has the wrong size to be used in an address.
}

fn void address_8()
{
	asm { movl $eax, [$rax + $cl]; } // #error: '$cl' has the wrong size to be used in an address.
}

fn void address_mixed()
{
	asm { movl $eax, [$rax + $ecx]; } // #error: The index register size (32) does not match the base register size (64).
}

fn void address_xmm()
{
	asm { movl $eax, [$xmm0]; } // #error: '$xmm0' has the wrong size to be used in an address.
}

fn void address_scaled_stack_pointer()
{
	asm { movl $eax, [$rax + $rsp * 4]; } // #error: The stack pointer can't be used as an index.
}

fn void address_both_stack_pointer()
{
	asm { movl $eax, [$rsp + $rsp]; } // #error: The stack pointer can't be used as an index.
}

fn void address_scale()
{
	asm { movl $eax, [$rax + $rcx << 4]; } // #error: The index may only be shifted by 0-3.
}

fn void address_negative_index()
{
	asm { movl $eax, [$rax - $rcx]; } // #error: The index can't be subtracted on this target.
}

fn void address_offset()
{
	asm { movl $eax, [$rax + 0x80000000]; } // #error: The offset is limited to 32 bits signed.
}

fn void address_variable()
{
	short s;
	asm { movl $eax, [s]; } // #error: 'short' is not supported in this position, convert it to a valid type, like 'long'.
}

fn void two_memory_operands()
{
	int a;
	int b;
	asm { movl [&a], [&b]; } // #error: 'movl' can only have a single memory operand.
}

fn void shift()
{
	int a;
	int b;
	asm { shll a, $dl; } // #error: '$dl' is not valid in this slot, only specific registers like '$cl' are.
	asm { shll a, b; } // #error: This slot only accepts specific registers, like '$cl'.
}

fn void function_by_value()
{
	asm { movq $rax, func; } // #error: A function needs to be passed by address, use '&func'.
}

fn void function_memory()
{
	asm { movq $rax, [&func]; } // #error: The memory of a function can't be accessed.
}

fn void immediate()
{
	long x;
	asm { movb $al, 256; } // #error: 'movb' expected 'ichar' limited to 8 bits.
	asm { addq x, 0x80000000; } // #error: 'addq' expected 'int' limited to 32 bits.
}

const int FOUR = 4;

fn void constant()
{
	asm { movl FOUR, $eax; } // #error: 'movl' does not support a direct integer constant here.
	asm { movl [&FOUR], $eax; } // #error: A constant can't be written to.
}


<*
 @param [in] a
 @param [out] b
*>
fn void in_param_real(int* a, int* b = null)
{
	asm { movl [a], 1; } // #error: 'in' parameters may not be assigned to.
	asm { movl $eax, [b]; } // #error: 'out' parameters may not be read.
}

fn void optional()
{
	int? x = 1;
	asm { movl x, 1; } // #error: Optional variables are not allowed in asm.
}

fn void changed_register()
{
	int x;
	int y;
	asm
	{
		movl x, 5; // #error: 'x' is changed in the asm block, so it can't be used both by value and by address
		movl y, [&x];
	}
}

fn void changed_memory()
{
	int x;
	int y;
	asm
	{
		movl [&x], 5;
		movl y, x; // #error: 'x' is changed in the asm block, so it can't be used both by value and by address
	}
}

fn void changed_in_loop()
{
	int x = 10;
	int y;
	asm
	{
	LOOP:
		movl y, [&x];
		subl x, 1; // #error: 'x' is changed in the asm block, so it can't be used both by value and by address
		jne LOOP;
	}
}

int global;

fn void float_constant()
{
	asm { addsd $xmm0, 1.0; } // #error: The value needs to be in memory here, use the address of a variable, like '[&foo]'.
}

fn void address_then_change()
{
	int x = 1;
	int y;
	asm
	{
		movq $rax, &x;
		movl x, 7; // #error: 'x' is changed in the asm block, so it can't be used both by value and by address
		movl y, [$rax];
	}
}

fn void change_by_offset()
{
	int y;
	asm
	{
		movl [&global + 0], 5;
		movl y, global; // #error: 'global' is changed in the asm block, so it can't be used both by value and by address
	}
}

const int CONSTANT = 77;

fn void constant_write()
{
	asm { movl [&CONSTANT + 0], 5; } // #error: A constant can't be written to.
}

fn void address_as_index()
{
	int y;
	long i;
	asm
	{
		movl [i + &global], 5;
		movl y, global; // #error: 'global' is changed in the asm block, so it can't be used both by value and by address
	}
	asm { movl [i + &CONSTANT], 5; } // #error: A constant can't be written to.
}

fn void stack_push()
{
	asm
	{
		nop;
		pushq 1; // #error: Changing the stack or frame pointer requires 'asm @align'
	}
}

fn void stack_write()
{
	asm { subq $rsp, 16; } // #error: Changing the stack or frame pointer requires 'asm @align'
}

fn void frame_write()
{
	asm { movq $rbp, 1; } // #error: Changing the stack or frame pointer requires 'asm @align'
}

fn void stack_allowed(long x)
{
	asm { movq x, $rsp; movq x, $rbp; }
	asm @align { pushq $rbp; popq $rbp; }
}

fn void a_test() @test
{
}

fn void call_test_function()
{
	asm @align
	{
		call &a_test; // #error: You may not take the address of a '@test' function
	}
}

fn void high_byte(long l, char* p)
{
	asm { movb $ah, $r8b; } // #error: This requires a REX prefix, so it can't be used in the same instruction as '$ah'.
	asm { movb $sil, $bh; } // #error: This requires a REX prefix, so it can't be used in the same instruction as '$bh'.
	asm { movb $ch, [$r8]; } // #error: This requires a REX prefix, so it can't be used in the same instruction as '$ch'.
	asm { movb [p + $r9], $dh; } // #error: This requires a REX prefix, so it can't be used in the same instruction as '$dh'.
	asm { movzbq $rax, $ah; } // #error: This requires a REX prefix, so it can't be used in the same instruction as '$ah'.
	asm { movzbq l, $ah; } // #error: This requires a REX prefix, so it can't be used in the same instruction as '$ah'.
	asm { movb $ah, $bh; movb $al, $ch; movb $ah, [$rsi + $rdi]; }
}

fn void clobber_errors(long x)
{
	asm @clobber(x) { nop; } // #error: Expected a valid register name.
	asm @clobber($rbx, $foo) { nop; } // #error: Expected a valid register name.
	asm @clobber([$rbx]) { nop; } // #error: Expected a valid register name.
	asm @clobber($rsp) { nop; } // #error: Changing the stack or frame pointer requires 'asm @align'
	asm("nop") @clobber($foo); // #error: Expected a valid register name.
	asm("nop") @clobber($rbp); // #error: Changing the stack or frame pointer requires 'asm @align'
	asm("nop") @align @clobber($rbp);
	asm @align @clobber($rsp, $r12d, $xmm0) { nop; }
}

fn void naked_clobber() @naked
{
	asm @clobber($rsp) { ret; }
}

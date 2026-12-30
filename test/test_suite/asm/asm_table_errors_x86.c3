// #opt: --use-stdlib=no
// #target: linux-x86
module test;

fn void not_64_bit(int x)
{
	asm { aaa; }
	asm { imull x, x, 7; }
	asm { imulq $eax; } // #error: Unknown instruction for the current target.
	asm { pextrq $eax, $xmm1, 1; } // #error: Unknown instruction for the current target.
	asm { swapgs; } // #error: Unknown instruction for the current target.
}

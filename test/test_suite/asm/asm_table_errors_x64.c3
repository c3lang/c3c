// #opt: --use-stdlib=no
// #target: linux-x64
module test;

fn void operands(long x, int y, long* p)
{
	asm { imulq x, x, x, x; } // #error: Too many arguments to instruction 'imulq', expected 3.
	asm { imulq x, x, x; } // #error: An integer was not expected here.
	asm { imulq x, y; } // #error: 'int' is not supported in this position
	asm { bsfq x; } // #error: Too few arguments to instruction 'bsfq', expected 2.
	asm { vaddps $ymm1, $ymm2, x; } // #error: The value needs to be in memory here
	asm { pshufd $xmm1, $xmm2, 256; } // #error: 'pshufd' expected 'ichar' limited to 8 bits.
	asm { cvtsi2sdq $xmm1, y; } // #error: 'int' is not supported in this position
	asm { aaa; } // #error: Unknown instruction for the current target.
}

<*
 @param [&out] p
*>
fn void partial_write(float* p)
{
	asm { vmaskmovps [p], $xmm1, $xmm2; } // #error: 'out' parameters may not be read
}

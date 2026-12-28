// #opt: --use-stdlib=no
// #target: linux-aarch64
module test;

fn void immediate(int i, long l)
{
	asm
	{
		mov $w0, 0xFFFFFFFF;
		mov $w0, -0x80000000;
		mov i, 0xFFFFFFFF;
		mov $x0, 0x100000000;
		mov l, -0x80000001;
	}
	asm { mov $w0, 0x100000000; } // #error: 'mov' expected 'uint' limited to 32 bits.
	asm { and $w0, $w1, 0xFFFFFFFFFFFFFFF0; } // #error: 'and' expected 'uint' limited to 32 bits.
	asm { mov $w0, -0x80000001; } // #error: 'mov' expected 'int' limited to 32 bits.
	asm { orr i, $w1, -0x80000001; } // #error: 'orr' expected 'int' limited to 32 bits.
	asm { tst (i + 1), 0x100000000; } // #error: 'tst' expected 'uint' limited to 32 bits.
}

// #opt: --use-stdlib=no
// #target: linux-riscv64
module test;

fn void change_frame_pointer(long* p)
{
	asm { li $s0, 1; } // #error: The frame pointer may only be changed in '@naked' functions
	asm { li $fp, 1; } // #error: The frame pointer may only be changed in '@naked' functions
	asm { ld $x8, [p]; } // #error: The frame pointer may only be changed in '@naked' functions
	asm("nop") @clobber($s0); // #error: The frame pointer may only be changed in '@naked' functions
}

fn void read_frame_pointer(long* p)
{
	long x;
	asm { mv x, $s0; }
	asm { li $s1, 1; }
}

fn void naked_frame_pointer() @naked
{
	asm @clobber($s0) { li $s0, 1; ret; }
}

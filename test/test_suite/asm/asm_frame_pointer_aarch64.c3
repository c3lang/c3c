// #opt: --use-stdlib=no
// #target: linux-aarch64
module test;

fn void change_frame_pointer(long* p)
{
	asm { mov $x29, 1; } // #error: The frame pointer may only be changed in '@naked' functions
	asm { mov $w29, 1; } // #error: The frame pointer may only be changed in '@naked' functions
	asm { ldp $x29, $x30, [p]; } // #error: The frame pointer may only be changed in '@naked' functions
	asm @align { mov $x29, 1; } // #error: The frame pointer may only be changed in '@naked' functions
	asm @clobber($x29) { nop; } // #error: The frame pointer may only be changed in '@naked' functions
	asm("nop") @clobber($x29); // #error: The frame pointer may only be changed in '@naked' functions
}

fn void read_frame_pointer(long* p)
{
	long x;
	asm { mov x, $x29; }
	asm { str $x29, [p]; }
	asm { mov $x28, 1; }
}

fn void naked_frame_pointer() @naked
{
	asm @clobber($x29) { mov $x29, 1; ret; }
}

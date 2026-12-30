// #opt: --use-stdlib=no
// #target: macos-x64
module test;

int global;

fn void param(int a) @naked
{
	asm { movl $eax, a; } // #error: Parameters may not be directly accessed in '@naked' functions
}

fn void read_global() @naked
{
	asm { movl $eax, global; } // #error: Variables and expressions can't be used in the asm of a '@naked' function
}

fn void write_global() @naked
{
	asm { movl global, $eax; } // #error: Variables and expressions can't be used in the asm of a '@naked' function
}

fn void address() @naked
{
	asm { movl $eax, [&global]; } // #error: Variables and expressions can't be used in the asm of a '@naked' function
}

fn void expression() @naked
{
	asm { movl $eax, (global + 1); } // #error: Variables and expressions can't be used in the asm of a '@naked' function
}

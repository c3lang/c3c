// #target: linux-x64
// #opt: --use-stdlib=no
module test;

struct Foo { int a; }

fn void errors(int x)
{
	asm { emit x; } // #error: Expected a compile time expression
	asm { emit true; } // #error: 'emit' expects a constant integer, float, double, string or bytes.
	asm { emit (float16)1.0; } // #error: 'emit' expects a constant integer, float, double, string or bytes.
	asm { emit (Foo) { 1 }; } // #error: 'emit' expects a constant integer, float, double, string or bytes.
	asm { emit (char[2])"abc"; } // #error: Arrays of different lengths may not be converted.
	asm { emit.b 3; } // #error: Unknown instruction for the current target.
}

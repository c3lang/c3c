// #opt: --use-stdlib=no
// #target: linux-x64
module test;

fn void callee() @naked
{
	asm { ret; }
}

fn void inline_call()
{
	callee() @inline; // #error: A '@naked' function can't be inlined.
}

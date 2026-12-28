// #opt: --use-stdlib=no
// #target: linux-x64
module test;

fn void naked_inline() @naked @inline // #error: @inline cannot be combined with @naked.
{
	asm { ret; }
}

fn void inline_naked() @inline @naked // #error: @naked cannot be combined with @inline.
{
	asm { ret; }
}

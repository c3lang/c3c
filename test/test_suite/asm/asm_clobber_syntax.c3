// #opt: --use-stdlib=no
// #target: linux-x64
module test;

fn void missing_list()
{
	asm @clobber { nop; } // #error: Expected a list of registers, like '($foo, $bar)'.
}

fn void empty_list()
{
	asm @clobber() { nop; } // #error: This doesn't look like an asm argument.
}

fn void unknown_attribute()
{
	asm @foo { nop; } // #error: Only '@pure', '@align' and '@clobber' attributes are allowed.
}

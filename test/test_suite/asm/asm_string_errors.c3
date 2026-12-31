// #opt: --use-stdlib=no
// #target: linux-x64
module test;

fn void unescaped_string()
{
	asm("movq $5, %rcx"); // #error: '$5' is not valid in an asm string
	asm("pushq $$5\npushq $rbx"); // #error: '$rbx' is not valid in an asm string
	asm("nop ${"); // #error: '$' is not valid in an asm string
	asm("$(nop$|nop$)"); // #error: '$' is not valid in an asm string
	asm("nop $"); // #error: '$' is not valid in an asm string
}

// #opt: --use-stdlib=no
// #target: linux-x64
module test;

fn void unescaped_string()
{
	asm("movq $5, %rcx"); // #error: Use '$$' for a '$' in an asm string.
	asm("nop ${"); // #error: Use '$$' for a '$' in an asm string.
	asm("$(nop$|nop$)"); // #error: Use '$$' for a '$' in an asm string.
	asm("nop $"); // #error: Use '$$' for a '$' in an asm string.
}

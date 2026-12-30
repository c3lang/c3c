// #target: linux-riscv32
module test;

fn void only_rv64(int x)
{
	asm { addw x, x, x; } // #error: Unknown instruction
}

fn void shift_size(int x)
{
	asm { rori x, x, 32; } // #error: limited to 5 bits
}

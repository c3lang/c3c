// #target: linux-riscv64
module test;

fn void wrong_size(double d, float f)
{
	asm { fadd.d d, d, f; } // #error: is not supported in this position
}

fn void integer_for_float(double d, long x)
{
	asm { fadd.d d, d, x; } // #error: An integer was not expected here
}

fn void wrong_register()
{
	asm { vadc.vvm $v2, $v4, $v6, $v1; } // #error: is not valid in this slot
}

fn void too_wide(double d)
{
	asm { vfwadd.vf $v8, $v12, d; } // #error: is not supported in this position
}

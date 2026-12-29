// #target: linux-aarch64
module test;

fn void integer_for_float(double d, long x)
{
	asm { fadd d, d, x; } // #error: An integer was not expected here
}

fn void float_for_integer(double d, long x)
{
	asm { ldaddal x, d, [&x]; } // #error: A floating point value was not expected here
}

fn void wrong_register()
{
	asm { aese $v0_16b, $s1; } // #error: is not valid in this slot
}

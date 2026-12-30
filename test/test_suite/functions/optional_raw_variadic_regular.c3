// #opt: --use-stdlib=no
fn int? sum(int n, ...) // #error: C-style variadic arguments '...' are not supported for regular functions
{
	return n;
}

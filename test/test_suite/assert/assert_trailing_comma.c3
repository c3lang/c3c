// #opt: --use-stdlib=no
// #opt: --strip-unused=no
fn void test(int x)
{
	assert(x > 0,);
	assert(x > 0, "x must be positive",);
	assert(
		x > 0,
		"x is %d",
		x,
	);
}

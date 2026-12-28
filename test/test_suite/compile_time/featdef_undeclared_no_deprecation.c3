// #opt: --use-stdlib=no
// #opt: --strip-unused=no
// #deprecation: no
module test;

fn void test()
{
	$assert !$feat(UNDECLARED);
}

// #opt: --use-stdlib=no
// #opt: --strip-unused=no
module test;

fn usz example()
{
	return lengthof({ 1, 2, 3 });
}

fn void test()
{
	$assert lengthof({ 1, 2, 3 }) == 3;
	$assert lengthof({}) == 0;
}

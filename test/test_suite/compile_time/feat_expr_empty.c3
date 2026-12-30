// #opt: --use-stdlib=no
module test;

fn void test_empty()
{
	$assert $feat(); // #error: An expression was expected
}

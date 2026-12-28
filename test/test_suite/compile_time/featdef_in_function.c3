// #opt: --use-stdlib=no
module test;
fn void test()
{
	$featdef FOO; // #error: $featdef is only valid at the top level
}

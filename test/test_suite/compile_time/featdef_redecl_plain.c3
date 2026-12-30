// #opt: --use-stdlib=no
// #opt: --strip-unused=no
module test;
$featdef A;

module test2;
$featdef A;

fn void test()
{
	$assert !$feat(A);
}

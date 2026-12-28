// #opt: --use-stdlib=no
// #opt: --strip-unused=no
module test;
$featdef ON;
$featdef PLAIN;
$featdef BOTH = !ON & !PLAIN;

fn void test()
{
	$assert !$feat(ON);
	$assert !$feat(PLAIN);
	$assert $feat(BOTH);
}

// #opt: --use-stdlib=no
// #opt: --strip-unused=no
// #opt: -D
// #opt: A
module test;
$featdef A;
$featdef B = A;
$featdef C = !A;

fn void test()
{
	$assert $feat(A);
	$assert $feat(B);
	$assert !$feat(C);
}

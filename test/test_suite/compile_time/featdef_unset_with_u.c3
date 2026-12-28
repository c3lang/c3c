// #opt: --use-stdlib=no
// #opt: --strip-unused=no
// #opt: -D
// #opt: A
// #opt: -U
// #opt: A
module test;
$featdef A;
$featdef B = A;

fn void test()
{
	$assert !$feat(A);
	$assert !$feat(B);
}

// #opt: --use-stdlib=no
// #opt: --strip-unused=no
module test;
$featdef C = B & !A;
$featdef B = A | !A;
$featdef A;
$featdef D = (MACOS | !MACOS) & (A | C);

fn void test()
{
	$assert !$feat(A);
	$assert $feat(B);
	$assert $feat(C);
	$assert $feat(D);
}

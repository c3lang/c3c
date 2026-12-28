// #opt: --use-stdlib=no
// #opt: --strip-unused=no
module test;
$featdef DECLARED;

fn void test()
{
	$assert !$feat(DECLARED);
	$assert !$feat(UNDECLARED); // #warning: This feature has not been defined
}

module test;
$featdef ON default true;
$featdef OFF default false;
$featdef PLAIN;
$featdef ON default true;
$featdef OFF;
$featdef BOTH = ON & !OFF & !PLAIN;

fn void test()
{
	$assert $feat(ON);
	$assert !$feat(OFF);
	$assert !$feat(PLAIN);
	$assert $feat(BOTH);
}

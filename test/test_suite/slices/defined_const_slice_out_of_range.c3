// #opt: --use-stdlib=no
// #opt: --no-entry
fn int main()
{
	const char[] ARR = { 1, 2, 3, 4, 5 };
	$echo $defined(ARR[5]);
	return 0;
}
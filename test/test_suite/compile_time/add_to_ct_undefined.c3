// #opt: --use-stdlib=no
// #opt: --no-entry
fn int main()
{
	var $a;
	$a += 1; // #error: not yet initialized
	return 0;
}
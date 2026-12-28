// #opt: --use-stdlib=no
// #opt: --no-entry
fn void test(uint a = x) {} // #error: 'x' could not be found

fn void main()
{
	test(1);
}

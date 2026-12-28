// #opt: --use-stdlib=no
// #opt: --no-entry
fn void print(int... nums, String test) { }
macro void mprint(int... nums, String test) { }

fn void main()
{
	print(1, 2, 3, "numbers"); // #error: You cannot cast 'String' to 'int'
	mprint(1, 2, 3, "numbers"); // #error: You cannot cast 'String' to 'int'
}

// #opt: --use-stdlib=no
// #target: macos-aarch64
module test;
faultdef BAR;
extern fn void use(int x);
extern fn int? getf(int x);

macro int? fail(int x)
{
	return BAR~;
}

fn int? test(int y) @export
{
	if (y > 1) { fail(1)!; } else { fail(2)!; }
	for (int i = 0; catch getf(i); i++) use(i);
	return 3;
}

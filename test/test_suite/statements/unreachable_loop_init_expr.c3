// #opt: --use-stdlib=no
// #target: macos-aarch64
module test;
faultdef BAR;
extern fn void use(int x);
extern fn int get(int x);
extern fn int? getf(int x);

macro int? fail(int x)
{
	return BAR~;
}

fn int? test(int y) @export
{
	for (use(fail(1)!); catch getf(1);) {}
	return 3;
}

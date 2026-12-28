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
	do
	{
		if (catch getf(1)) use(1);
		use(2);
	}
	while (true);
}

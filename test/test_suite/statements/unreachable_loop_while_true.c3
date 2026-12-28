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
	while (true)
	{
		for (int j = 0; j < y; j++) use(j);
	}
}

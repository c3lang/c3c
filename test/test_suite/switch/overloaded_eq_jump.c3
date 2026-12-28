// #opt: --use-stdlib=no
typedef Mod10 = int;
fn bool Mod10.eq(self, Mod10 other) @operator(==) => (int)self % 10 == (int)other % 10;

fn void test(Mod10 m)
{
	switch (m) @jump // #error: cannot use a jump table
	{
		case (Mod10)1: break;
		default: break;
	}
}

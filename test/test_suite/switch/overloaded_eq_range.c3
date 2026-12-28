// #opt: --use-stdlib=no
typedef Mod10 = int;
fn bool Mod10.eq(self, Mod10 other) @operator(==) => (int)self % 10 == (int)other % 10;

fn void test(Mod10 m)
{
	switch (m)
	{
		case (Mod10)1..(Mod10)3: break; // #error: Ranges are not supported for switching over 'Mod10'
		default: break;
	}
}

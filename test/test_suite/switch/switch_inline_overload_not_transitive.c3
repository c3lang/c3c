// #opt: --use-stdlib=no
struct Pair { int a; }
fn bool Pair.eq(&self, Pair other) @operator(==) => self.a == other.a;
typedef WrapPair = inline Pair;

fn void test(WrapPair w)
{
	switch (w) // #error: You cannot switch over 'WrapPair'
	{
		default: break;
	}
}

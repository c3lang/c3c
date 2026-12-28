// #opt: --use-stdlib=no
struct Pair { int a; }
fn bool Pair.eq(&self, Pair other) @operator(==) => self.a == other.a;
struct Outer { inline Pair p; int extra; }

fn void test(Outer o1, Outer o2)
{
	bool b = o1 == o2; // #error: does not support comparisons
}

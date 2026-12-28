// #opt: --use-stdlib=no
module test;
struct Foo { inline int[] x; }
struct Baz { inline int[4] a; }

fn void test(Foo f, Baz z)
{
	$assert !$defined(lengthof(f));
	$assert !$defined(lengthof(z));
	usz a = lengthof(f); // #error: 'Foo' does not support lengthof()
}

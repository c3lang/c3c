// #opt: --use-stdlib=no
enum Foo { ABC, DEF, GHI, JKL }
enum Bar : char { X, Y, Z }

fn void test_ordinal()
{
	Foo[<3>] e = { ABC, GHI, JKL };
	int[<3>] o = e.ordinal;
	$assert $Typeof(e.ordinal) == int[<3>];
	Bar[<2>] b = { Z, X };
	char[<2>] bo = b.ordinal;
	$assert $Typeof(b.ordinal) == char[<2>];
	const Foo[<2>] C = { DEF, GHI };
	$assert C.ordinal == { 1, 2 };
}

fn void test_from_ordinal()
{
	int[<2>] i = { 1, 3 };
	Foo[<2>] f = Foo::from_ordinal(i);
	$assert $Typeof(Foo::from_ordinal(i)) == Foo[<2>];
	char[<3>] c = { 2, 0, 1 };
	Bar[<3>] b = Bar::from_ordinal(c);
	$assert Foo::from_ordinal((int[<2>]){ 0, 3 }) == { ABC, JKL };
	Foo[<2>] round = Foo::from_ordinal(f.ordinal);
}

fn void test_from_ordinal_errors()
{
	Foo[<2>] f = Foo::from_ordinal((int[<2>]){ 1, 4 }); // #error: exceeds the max ordinal
}

fn void test_from_ordinal_errors2()
{
	Foo[<2>] f = Foo::from_ordinal((int[<2>]){ -1, 0 }); // #error: negative numbers
}

fn void test_from_ordinal_errors3()
{
	Foo[<2>] f = Foo::from_ordinal((float[<2>]){ 1, 0 }); // #error: The ordinal should be an integer
}

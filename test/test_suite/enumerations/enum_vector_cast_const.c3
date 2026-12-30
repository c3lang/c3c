// #opt: --use-stdlib=no
enum Foo { A, B }
const int[<2>] OK = { 1, 1 };
const int[<2>] TOO_BIG = { 0, 2 };

fn void test1()
{
	Foo[<2>] f = (Foo[<2>])(int[<2>]){ 1, 99 }; // #error: The value '99' exceeds the max ordinal '1'
}

fn void test2()
{
	Foo[<2>] f = (Foo[<2>])(int[<2>]){ -1, 0 }; // #error: Casting a negative number cannot yield a valid enum
}

fn void test3()
{
	Foo[<2>] f = (Foo[<2>])TOO_BIG; // #error: The value '2' exceeds the max ordinal '1'
}

fn void test4()
{
	Foo[<2>] f = (Foo[<2>])(char[<2>]){ [1] = 2 }; // #error: The value '2' exceeds the max ordinal '1'
}

fn void test5()
{
	Foo[<2>] f = (Foo[<2>])(int[<2>]){ 1, 0 };
	Foo[<3>] z = (Foo[<3>])(int[<3>]){};
	$assert (Foo[<2>])OK == { B, B };
	$assert $defined((Foo[<2>])OK);
	$assert !$defined((Foo[<2>])TOO_BIG);
}

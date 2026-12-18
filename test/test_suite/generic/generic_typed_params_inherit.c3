module test;
import foo;

fn int main()
{
	$assert $Typeof(foo::size{3}())::typeid == char::typeid;
	$assert $Typeof(foo::get_val{3}())::typeid == ichar::typeid;
	foo::Bar{3} b;
	return 0;
}

module foo <SIZE>;
macro size() => SIZE;

module foo <char SIZE>;
struct Sized { int[SIZE] x; }

module foo;
macro get_val() <VAL> => VAL;
struct Bar <ichar VAL>
{
	int[VAL] x;
}

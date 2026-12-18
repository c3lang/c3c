module test;
import foo;

enum Opt { NONE, ENABLE, DISABLE }

fn int main()
{
	foo::Holder{ENABLE} h;
	$assert foo::get_opt{DISABLE}() == Opt.DISABLE;
	$assert $Typeof(foo::size{3}())::typeid == char::typeid;
	$assert foo::Sized{3}::typeid == foo::Sized{(char)3}::typeid;
	foo::Bar{(char)200} x = foo::make();
	return 0;
}

module foo <Opt OPTS>;
import test;
struct Holder { int x; }
macro get_opt() => OPTS;

module foo <char SIZE>;
struct Sized { int[SIZE] x; }

module foo <SIZE>;
macro size() => SIZE;

module foo <N>;
struct Bar { int x; }

module foo <char M>;
fn Bar{M} make() => {};

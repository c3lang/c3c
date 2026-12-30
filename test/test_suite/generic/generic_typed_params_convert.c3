// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;

fn int main()
{
	$assert $Typeof(foo::size{3}())::typeid == char::typeid;
	$assert foo::Sized{3}::typeid == foo::Sized{(char)3}::typeid;
	$assert foo::Sized{255}::typeid != foo::Sized{3}::typeid;
	$assert $Typeof(foo::big{3}())::typeid == long::typeid;
	return 0;
}

module foo <char SIZE>;
struct Sized { int[SIZE] x; }
macro size() => SIZE;

module foo <long VAL>;
macro big() => VAL;

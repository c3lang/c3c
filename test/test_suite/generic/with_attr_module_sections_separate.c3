// #opt: --use-stdlib=no
// #opt: --no-entry
module foo <Type>;
struct Foo { Type a; }

module foo <Type>;
struct Bar { char[Type::size - 8] pad; }

module foo <Key, Value>;
struct Map { Key k; Value v; }

module test;
import foo;
fn void main()
{
	foo::Foo{int} f;
	foo::Map{int, double} m;
}

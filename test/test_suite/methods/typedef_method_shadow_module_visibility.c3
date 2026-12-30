// #opt: --use-stdlib=no
// #opt: --no-entry
module foo;

struct Inner { int hello; }
typedef Foo = Inner;
typedef Bar = Inner;

module foo_private @private;
import foo;

fn int foo::Foo.hello(&self) => 1; // #warning: The module visibility is ignored for methods

module foo_local @local;
import foo;

fn int foo::Bar.hello(&self) => 2; // #warning: The module visibility is ignored for methods

module test;
import foo, foo_private, foo_local;

fn void main()
{
	foo::Foo f;
	foo::Bar b;
	int x = f.hello();
	int y = b.hello();
}

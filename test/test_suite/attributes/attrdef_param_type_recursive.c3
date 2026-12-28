// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
attrmacro @Foo(char[Abc::size] b) = @tag("n", 1); // #error: Recursive declaration of attribute '@Foo'
struct Abc
{
	int x @Foo({});
}

fn void main() {}

// #opt: --use-stdlib=no
module test;
$featdef USE_FOO;
struct Foo <Type> @feat(USE_FOO) { Type a; }
struct Baz <.Foo> { Type b; } // #error: not a generic declaration

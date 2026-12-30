// #opt: --use-stdlib=no
module test;
struct Foo <Type> @private { Type a; }
struct Baz <.Foo> { Type b; } // #error: visibility

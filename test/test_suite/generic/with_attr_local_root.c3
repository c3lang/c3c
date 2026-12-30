// #opt: --use-stdlib=no
module test;
struct Foo <Type> @local { Type a; }
struct Baz <.Foo> { Type b; } // #error: higher visibility

// #opt: --use-stdlib=no
module test;
struct Foo <Type> { Type a; }
struct Baz <.Foo> { Type b; }
struct Qux <.Baz> { Type c; } // #error: is a generic extension itself

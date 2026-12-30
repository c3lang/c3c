// #opt: --use-stdlib=no
module test <Type>;
struct Foo { Type a; }
struct Baz <.Foo> { Type b; } // #error: generic module

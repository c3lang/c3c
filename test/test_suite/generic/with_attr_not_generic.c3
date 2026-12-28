// #opt: --use-stdlib=no
module test;
struct Foo { int a; }
struct Baz <.Foo> { int b; } // #error: generic

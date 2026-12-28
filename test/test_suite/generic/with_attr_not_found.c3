// #opt: --use-stdlib=no
module test;
struct Baz <.Foo> { int b; } // #error: 'Foo'

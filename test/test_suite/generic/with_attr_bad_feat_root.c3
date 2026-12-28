// #opt: --use-stdlib=no
module test;
struct Foo <Type> @feat(UNDEFINED_FEATURE) { Type a; } // #warning: has not been defined
struct Baz <.Foo> { Type b; } // #error: not a generic declaration

// #opt: --use-stdlib=no
module foo <Type> @local;
struct Foo { Type a; }

module foo <.Foo>; // #error: not a generic declaration
struct Baz { Type c; }

// #opt: --use-stdlib=no
module foo <Type>;
struct Foo { Type a; }

<*
 @require Type::size > 1
*>
module foo <.Foo>; // #error: first declaration of the generic group
struct Bar { Type b; }

// #opt: --use-stdlib=no

alias Foo = fn void(Foo* x); // #error: Recursive definition

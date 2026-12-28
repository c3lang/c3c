// #opt: --use-stdlib=no
module test;

struct Foo { int x; }
fn int Foo.a(&self) @operator(&x) => 0; // #error: 'operator' requires an operator type argument
fn int Foo.b(&self) @operator(++x) => 0; // #error: 'operator' requires an operator type argument
fn int Foo.c(&self) @operator(--x) => 0; // #error: 'operator' requires an operator type argument

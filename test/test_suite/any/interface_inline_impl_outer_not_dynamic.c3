// #opt: --use-stdlib=no
interface Foo { fn void foo(); }

struct FooImpl (Foo) { int x; }
fn void FooImpl.foo(&self) @dynamic {}

struct Outer (Foo) { inline FooImpl f; }
fn void Outer.foo(&self) {} // #error: must be marked '@dynamic'

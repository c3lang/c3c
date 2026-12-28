// #opt: --use-stdlib=no
interface Foo { fn void foo(); }
interface Bar : Foo { fn void bar(); }

struct FooImpl (Foo) { int x; }
fn void FooImpl.foo(&self) @dynamic {}

struct Ok (Bar) { inline FooImpl f; }
fn void Ok.bar(&self) @dynamic {}

struct NotInline (Bar) { FooImpl f; } // #error: was not fully implemented
fn void NotInline.bar(&self) @dynamic {}

struct MissingBar (Bar) { inline FooImpl f; } // #error: was not fully implemented

struct NoMethods { int x; }
struct InlineNoMethods (Foo) { inline NoMethods f; } // #error: was not fully implemented

struct InlineInt (Foo) { inline int f; } // #error: was not fully implemented

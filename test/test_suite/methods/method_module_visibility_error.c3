// #opt: --use-stdlib=no
// #opt: --warn-methodvisibility=error
module test @local;

struct Foo { int a; }

fn void Foo.ok(self) {}
fn void int.hello(self) {} // #error: Methods cannot have a visibility lower than its type


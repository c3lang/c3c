// #opt: --use-stdlib=no
// #opt: --no-entry
module test_local @local;

struct LocalFoo { int a; }
struct PubFoo @public { int a; }
struct PrivFoo @private { int a; }

fn void int.hello(self) {} // #warning: The module visibility is ignored for methods
fn void int[].hello2(self) {} // #warning: The module visibility is ignored for methods
fn void LocalFoo.ok(self) {}
fn void PubFoo.bad(self) {} // #warning: The module visibility is ignored for methods
fn void PrivFoo.bad(self) {} // #warning: The module visibility is ignored for methods
macro void int.mhello(self) {} // #warning: The module visibility is ignored for methods

module test_private @private;

struct Foo { int a; }
struct PubBar @public { int a; }
struct LocalBaz @local { int a; }

fn void Foo.test(self) {}
fn void LocalBaz.test(self) {}
fn void PubBar.test(self) {} // #warning: The module visibility is ignored for methods
fn void int.test(self) {} // #warning: The module visibility is ignored for methods

module test_public;

struct Qux { int a; }
struct PrivQux @private { int a; }

fn void Qux.test(self) {}
fn void PrivQux.test(self) {}
fn void int.test2(self) {}

fn void main() {}

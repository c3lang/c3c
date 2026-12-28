// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
struct Foo { int a; }
struct OvGet { Foo[2] f; }
fn Foo OvGet.get(&self, usz i) @operator([]) => self.f[i];
fn usz OvGet.len(&self) @operator(len) => 2;
macro @addr_a(#x) => &#x.a; // #error: use '&&' instead of '&'

fn void main()
{
	OvGet og;
	int* p = @addr_a(og[0]);
}

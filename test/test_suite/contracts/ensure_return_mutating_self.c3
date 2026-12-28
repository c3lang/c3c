// #opt: --use-stdlib=no
// #opt: --no-entry
struct Foo { int a; }
<* @param [out] self *>
fn int Foo.set_out(&self) { self.a = 1; return 1; }
<* @param [inout] self *>
fn int Foo.bump(&self) => ++self.a;
<* @param [drop] self *>
fn int Foo.drop_it(&self) => 1;
<* @param [in] self *>
fn int Foo.get(&self) => self.a;

<* @ensure return.get() > 0 *>
macro Foo fine(int a) => { a };

<* @ensure return.set_out() > 0 *> // #error: cannot be called on 'return'
macro Foo out_self(int a) => { a };

<* @ensure return.bump() > 0 *> // #error: cannot be called on 'return'
macro Foo inout_self(int a) => { a };

<* @ensure return.drop_it() > 0 *> // #error: cannot be called on 'return'
macro Foo drop_self(int a) => { a };

<* @ensure return.bump() > 0 *> // #error: cannot be called on 'return'
macro Foo const_result() => { 3 };

<* @ensure return.bump() > 0 *> // #error: cannot be called on 'return'
fn Foo func_result(int a) => { a };

fn void main()
{
	int n = 1;
	fine(n);
	out_self(n);
	inout_self(n);
	drop_self(n);
	const_result();
	func_result(n);
}

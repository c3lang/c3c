// #opt: --use-stdlib=no
// #opt: --no-entry
struct Foo { int a; }

<* @ensure (return.a = 7) > 0 *> // #error: An assignable expression
macro Foo make(int x) { return { x }; }

fn void main()
{
	Foo f = make(3);
}

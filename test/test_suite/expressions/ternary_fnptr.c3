// #opt: --use-stdlib=no
// #opt: --no-entry
alias Func = fn void();
enum Cmd : uint (Func handler)
{
	A { true ? &f : null }
}
fn void f() {}
fn void main () {}
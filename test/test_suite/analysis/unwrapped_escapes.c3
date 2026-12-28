// #opt: --use-stdlib=no
// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;
faultdef FOO;
int*? gop;

fn int? get() => 1;

fn void escape_catch_cleared()
{
	int x;
	gop = &x;
	if (catch gop)
	{
		gop = null;
		return;
	}
	gop = null;
}
fn void escape_try_cleared()
{
	int x;
	gop = &x;
	if (try gop) gop = null;
}
fn void escape_fault_cleared()
{
	int x;
	gop = &x;
	gop = FOO~;
}
fn void escape_after_catch()
{
	int x;
	if (catch gop) return;
	gop = &x; // #error: still held when the function returns
}
fn int* return_unwrapped()
{
	int? x = get();
	if (catch x) return null;
	return &x; // #error: pointer to a local variable
}

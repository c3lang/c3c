// #opt: --use-stdlib=no
// #opt: --no-entry
fn int f(int x = f()) => x; // #error: nested scopes

fn void main()
{
	f(1);
}

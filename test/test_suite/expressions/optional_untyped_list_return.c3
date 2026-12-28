// #opt: --use-stdlib=no
// #opt: --no-entry
fn $Typeof({}) foo() {} // #error: A function may not return an untyped list, only macros may do so

fn int main()
{
	return 0;
}
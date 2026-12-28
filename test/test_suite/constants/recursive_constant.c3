// #opt: --use-stdlib=no
// #opt: --no-entry
fn int main()
{
	const A = x'1234' +++ (ichar[A]); // #error: Recursive definition of 'A'
}
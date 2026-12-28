// #opt: --use-stdlib=no
// #opt: --no-entry
fn int main()
{
	const A = x'1234' +++ (char[1])(ichar[1]) { 'A' };
	return 0;
}

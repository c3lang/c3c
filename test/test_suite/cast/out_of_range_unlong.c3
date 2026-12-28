// #opt: --use-stdlib=no
// #opt: --no-entry
fn int main()
{
	ulong x = ulong::max - 1;
	return 0;
}

fn int main2()
{
	ulong x1 = -1 + ulong::max; // #error: out of range
	return 0;
}
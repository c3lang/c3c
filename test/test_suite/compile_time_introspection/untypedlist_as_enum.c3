// #opt: --use-stdlib=no
// #opt: --no-entry
enum Enum : (untypedlist a) // #error: An associated value must be a runtime type, not an untyped list
{
	A {{1, 2}}
}

fn int main()
{
	return 0;
}
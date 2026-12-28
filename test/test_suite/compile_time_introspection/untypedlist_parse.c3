// #opt: --use-stdlib=no
fn int main()
{
	untypedlist* a; // #error: It's not possible to create a pointer to an untyped list
	return 0;
}
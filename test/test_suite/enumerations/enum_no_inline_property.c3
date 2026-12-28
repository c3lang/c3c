// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
constset MyEnum : inline short
{
	ITEM1,
	ITEM2,
}

fn int main(String[] args)
{
	$Typefrom("MyEnum").oops;  // #error: No method or inner struct/union 'MyEnum.oops'
	return 0;
}
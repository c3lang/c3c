// #opt: --use-stdlib=no
// #opt: --no-entry
union Foo
{
	int a;
	int b;
}

const Foo FOO = { .a = 1 };

int x = FOO.b + 1; // #error: must be a constant value

fn int main()
{
	return 0;
}

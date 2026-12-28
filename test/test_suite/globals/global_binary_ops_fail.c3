// #opt: --use-stdlib=no
// #opt: --no-entry
bitstruct Foo : int
{
	int a : 0..15;
}

const Foo FOO = { .a = 40 };
const Foo ZERO = {};

int a = 1 << (int)FOO;
int b = 1 >> (int)FOO;
int[<2>] c = -(int[<2>]){ 4, 2 } << (int[<2>]){ 1, 40 };
int d = 1 / (int)ZERO;
int e = 1 % (int)ZERO;

fn int main()
{
	return 0;
}

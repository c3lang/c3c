// #opt: --use-stdlib=no
// #opt: --no-entry
const char LIM = 26;
fn void take(char[<4>] v) {}
fn char[<4>] ret(char c) => c;
fn void main()
{
	char one = 1;
	char[<4>] a = LIM;
	a = 'a' - 26;
	a = one;
	take(1);
	take(LIM);
	take(one);
	a = ret(one);
	a = a + one;
	int[<4>] v1 = 1;
	bool[<4>] vb = (v1 == v1);
	vb = (v1 == v1);
}

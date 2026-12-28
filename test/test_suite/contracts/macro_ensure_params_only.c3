// #opt: --use-stdlib=no
// #opt: --no-entry
<* @ensure return == $y *>
macro int ct_param(int x, int $y) { return x; }

<* @ensure return == $z *> // #error: '$z' could not be found
macro int ct_body(int x) { var $z = 3; return x; }

fn void main()
{
	int b = ct_param(2, 2);
	int a = ct_body(3);
}

const N = 3;

<* @ensure return == N *>
macro int shadow() { const N = 4; return 3; }

fn void test_shadow()
{
	int x = shadow();
}

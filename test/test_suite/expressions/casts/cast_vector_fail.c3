// #opt: --use-stdlib=no
// #opt: --no-entry
module foo;
import std;
alias Vec4 = float[<4:simd>];
fn void test(Vec4* x)
{}
fn void test2(float[4]* x)
{}

fn int main(String[] args)
{
	float[4] a;
	Vec4 b;
	test(&a); // #error: Implicitly casting
	test(&b);
	test2(&a);
	test2(&b);
	return 1;
}

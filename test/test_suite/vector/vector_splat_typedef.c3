// #opt: --use-stdlib=no
typedef MyInt = int;
typedef MyConstInt @constinit = int;
alias MyVec = MyInt[<4>];
fn void take(MyInt[<4>] v) {}
fn void test1()
{
	MyInt[<4>] v = 1;   // #error: explicit cast
}
fn void test2()
{
	MyVec w = 1;        // #error: explicit cast
}
fn void test3()
{
	MyConstInt[<4>] c = 1;
	c = 2;
}
fn void test4(MyInt[<4>] v)
{
	v = 2;      // #error: explicit cast
}
fn void test5()
{
	take(3);    // #error: explicit cast
}
fn void test6()
{
	MyInt[<2>]? x = 1;   // #error: explicit cast
}
fn void test7()
{
	MyInt? x = 1;        // #error: explicit cast
}
fn void test8()
{
	int i = 1;
	MyInt[<2>] x = i;    // #error: explicit cast
}
fn void test9()
{
	MyInt m = (MyInt)1;
	int[<2>] x = m;      // #error: explicit cast
}

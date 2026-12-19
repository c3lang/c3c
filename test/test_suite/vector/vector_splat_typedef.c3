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

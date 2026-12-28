// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
typedef MyInt = int;
fn void main()
{
	foo::get{3}(); // #error: Implicitly casting 'int' to 'MyInt' is not permitted
}
module foo <MyInt X>;
import test;
macro get() => X;

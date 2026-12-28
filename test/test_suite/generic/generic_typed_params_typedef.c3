// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;

typedef MyInt = int;
alias MyAlias = MyInt;

fn int main()
{
	$assert $Typeof(foo::get{(MyInt)3}())::typeid == MyInt::typeid;
	$assert $Typeof(foo::get{(MyAlias)3}())::typeid == MyInt::typeid;
	return 0;
}

module foo <MyInt X>;
import test;
struct Bar { int x; }
macro get() => X;

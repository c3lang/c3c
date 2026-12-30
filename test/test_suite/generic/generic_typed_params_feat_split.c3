// #opt: --use-stdlib=no
// #opt: --no-entry
module foo <N>;
$featdef SMALL_SIZE;
macro get() => N;

module foo <char N> @feat(SMALL_SIZE);
struct Abc { int x; }

module foo <int N> @feat(!SMALL_SIZE);
struct Def { int x; }

module test;
import foo;
fn int main()
{
	$assert foo::get{300}() == 300;
	$assert $Typeof(foo::get{300}())::typeid == int::typeid;
	return 0;
}

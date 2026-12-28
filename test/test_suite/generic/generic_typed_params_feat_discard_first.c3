// #opt: --use-stdlib=no
// #opt: --no-entry
module colors;
enum Color { RED, GREEN }

module foo <Color N> @feat(NOT_ENABLED);
import colors;
fn void unused() {}

module foo <N>;
$featdef NOT_ENABLED;
macro get() => N;

module test;
import foo;
fn int main()
{
	$assert foo::get{300}() == 300;
	$assert $Typeof(foo::get{300}())::typeid == int::typeid;
	return 0;
}

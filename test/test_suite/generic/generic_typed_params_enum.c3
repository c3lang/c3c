// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;

enum Opt { NONE, ENABLE, DISABLE }

fn int main()
{
	foo::Holder{ENABLE} h;
	$assert foo::get_opt{DISABLE}() == Opt.DISABLE;
	$assert foo::is_disabled{DISABLE}();
	$assert !foo::is_disabled{NONE}();
	$assert foo::Holder{ENABLE}::typeid == foo::Holder{Opt.ENABLE}::typeid;
	return 0;
}

module foo <Opt OPTS>;
import test;
struct Holder { int x; }
macro get_opt() => OPTS;
macro bool is_disabled()
{
	$if OPTS == DISABLE:
		return true;
	$else
		return false;
	$endif
}

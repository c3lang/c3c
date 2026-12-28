// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;

faultdef SOME_FAULT, OTHER_FAULT;

fn int main()
{
	$assert foo::get_flag{true}();
	$assert $Typeof(foo::get_flag{false}())::typeid == bool::typeid;
	$assert foo::get_fault{SOME_FAULT}() == SOME_FAULT;
	return 0;
}

module foo <bool FLAG>;
macro get_flag() => FLAG;

module foo <fault ERR>;
macro get_fault() => ERR;

// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
fn void main()
{
	foo::get{int}();
}
module foo <typeid X>; // #error: Only integer, bool, fault and enum values may be generic arguments
macro get() => X;

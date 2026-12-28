// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
fn void main()
{
	foo::get_flag{1}(); // #error: 'int' cannot implicitly be converted to 'bool'
}
module foo <bool FLAG>;
macro get_flag() => FLAG;

// #opt: --use-stdlib=no
module test;
import foo;
typedef Type = int;
fn void main()
{
	foo::get_default{ichar, -1}();
}
module foo <Type, Type DEFAULT>; // #error: The type of a generic parameter cannot be another generic parameter
import test;
macro get_default() => DEFAULT;

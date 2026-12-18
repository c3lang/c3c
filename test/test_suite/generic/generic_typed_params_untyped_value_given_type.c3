module test;
import foo;
fn void main()
{
	foo::get{int}(); // #error: Expected a value, not a type, for parameter 'N'
}
module foo <N>;
macro get() => N;
